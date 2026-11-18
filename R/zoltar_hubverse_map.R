# Zoltar to hubverse mapping functions.
#
# Project-agnostic. Everything specific to one Zoltar project (unit parser,
# model ID map, point default) lives in src/settings.R and is passed in as
# arguments. Base R only, plus jsonlite for reading files, so the logic can be
# tested without hubverse packages (see tests/test_zoltar_hubverse_map.R).
#
# Used by src/01_inventory.R, src/02_build_tasks_json.R,
# src/05_convert_forecasts.R and src/06_validate.R.
#
# Zoltar formats: https://docs.zoltardata.com/fileformats/
# Valid prediction classes by target type: https://docs.zoltardata.com/targets/
#
# Why not zoltr::data_frame_from_forecast_data()? In zoltr 1.0.2 it has no
# branch for the `mean`, `median` and `mode` classes. They fall into the
# quantile branch, which loops over prediction$quantile (NULL), so those
# elements are silently dropped. It also turns every value into character.
# flatten_forecast() below handles all eight classes and keeps numbers numeric.

ZOLTAR_CLASSES <- c("bin", "named", "point", "sample", "quantile",
                    "mean", "median", "mode")

# ---- reading --------------------------------------------------------------

read_zoltar_json <- function(path) {
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# ---- scalars --------------------------------------------------------------

# One JSON scalar to character. Booleans become "true"/"false" (the hubverse
# pmf category spelling); numbers use 15 significant digits.
scalar_chr <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  if (is.logical(x)) return(if (is.na(x)) NA_character_ else tolower(as.character(x)))
  if (is.numeric(x)) return(as.character(x))
  as.character(x)
}

# One JSON scalar to double; NA when missing or not numeric.
scalar_num <- function(x) {
  if (is.null(x) || length(x) == 0L || !is.numeric(x)) return(NA_real_)
  as.numeric(x)
}

chr_vec <- function(l) vapply(l, scalar_chr, character(1), USE.NAMES = FALSE)
num_vec <- function(l) vapply(l, scalar_num, numeric(1), USE.NAMES = FALSE)

# Canonical character form of a numeric output_type_id (quantile level, bin
# lower bound). Used everywhere ids are compared, so it must stay the same in
# 01, 02, 05 and 06.
id_chr <- function(x) as.character(x)

# ---- units ----------------------------------------------------------------

#' Split Zoltar unit abbreviations into hubverse task ID columns.
#'
#' @param units character vector of Zoltar unit abbreviations.
#' @param mode "split" to parse with `pattern`, "verbatim" to keep the unit.
#' @param pattern perl regex with one capture group per name in `task_ids`.
#' @param task_ids names of the task ID columns produced in "split" mode.
#' @return data.frame with `zoltar_unit`, one column per task ID, and `ok`.
#'   In "verbatim" mode the single task ID column is a copy of the unit.
parse_units <- function(units, mode = c("split", "verbatim"),
                        pattern = NULL, task_ids = c("location", "race")) {
  mode <- match.arg(mode)
  units <- as.character(units)
  out <- data.frame(zoltar_unit = units, stringsAsFactors = FALSE)
  if (mode == "verbatim") {
    out[[task_ids[1]]] <- units
    out$ok <- !is.na(units) & nzchar(units)
    return(out)
  }
  m <- regmatches(units, regexec(pattern, units, perl = TRUE))
  ok <- lengths(m) == length(task_ids) + 1L
  for (j in seq_along(task_ids)) {
    v <- rep(NA_character_, length(units))
    v[ok] <- vapply(m[ok], function(g) g[[j + 1L]], character(1))
    out[[task_ids[j]]] <- v
  }
  out$ok <- ok
  out
}

# ---- flattening -----------------------------------------------------------

FLAT_COLS <- c("element", "unit", "target", "class", "cat", "prob", "quantile",
               "sample_idx", "value_num", "value_chr", "family",
               "param1", "param2", "param3", "retracted")

empty_flat <- function() {
  data.frame(element = integer(), unit = character(), target = character(),
             class = character(), cat = character(), prob = numeric(),
             quantile = numeric(), sample_idx = integer(),
             value_num = numeric(), value_chr = character(),
             family = character(), param1 = numeric(), param2 = numeric(),
             param3 = numeric(), retracted = logical(),
             stringsAsFactors = FALSE)
}

#' Flatten one Zoltar forecast (JSON parsed with simplifyVector = FALSE) into
#' one row per value, like Zoltar's CSV format but with typed columns.
#'
#' `element` numbers the prediction elements (unit x target x class) so that
#' reconciliation can count elements rather than rows. A retracted element
#' (prediction = null) is one row with `retracted` TRUE.
flatten_forecast <- function(fc) {
  preds <- fc$predictions
  n <- length(preds)
  if (n == 0L) return(empty_flat())
  parts <- vector("list", n)
  for (i in seq_len(n)) {
    p <- preds[[i]]
    pr <- p$prediction
    cls <- scalar_chr(p$class)
    k <- 1L
    cat <- NA_character_; prob <- NA_real_; q <- NA_real_; sidx <- NA_integer_
    vnum <- NA_real_; vchr <- NA_character_; fam <- NA_character_
    p1 <- NA_real_; p2 <- NA_real_; p3 <- NA_real_
    retracted <- is.null(pr)
    if (!retracted) {
      if (!cls %in% ZOLTAR_CLASSES) {
        stop(sprintf("element %d: unknown Zoltar class '%s'", i, cls), call. = FALSE)
      }
      if (cls == "bin") {
        cat <- chr_vec(pr$cat); prob <- num_vec(pr$prob); k <- length(cat)
        if (length(prob) != k) stop(sprintf("element %d: bin cat/prob lengths differ", i), call. = FALSE)
      } else if (cls == "quantile") {
        q <- num_vec(pr$quantile); vnum <- num_vec(pr$value); vchr <- chr_vec(pr$value)
        k <- length(q)
        if (length(vnum) != k) stop(sprintf("element %d: quantile/value lengths differ", i), call. = FALSE)
      } else if (cls == "sample") {
        vnum <- num_vec(pr$sample); vchr <- chr_vec(pr$sample); k <- length(vnum)
        sidx <- seq_len(k)
      } else if (cls == "named") {
        fam <- scalar_chr(pr$family)
        p1 <- scalar_num(pr$param1); p2 <- scalar_num(pr$param2); p3 <- scalar_num(pr$param3)
      } else {  # point, mean, median, mode
        vnum <- scalar_num(pr$value); vchr <- scalar_chr(pr$value)
      }
    }
    if (k == 0L) {  # an empty bin/quantile/sample list: keep the element visible
      k <- 1L; cat <- NA_character_; prob <- NA_real_; q <- NA_real_
      sidx <- NA_integer_; vnum <- NA_real_; vchr <- NA_character_
    }
    parts[[i]] <- list(
      element = rep(i, k), unit = rep(scalar_chr(p$unit), k),
      target = rep(scalar_chr(p$target), k), class = rep(cls, k),
      cat = rep_len(cat, k), prob = rep_len(prob, k), quantile = rep_len(q, k),
      sample_idx = rep_len(as.integer(sidx), k), value_num = rep_len(vnum, k),
      value_chr = rep_len(vchr, k), family = rep(fam, k),
      param1 = rep(p1, k), param2 = rep(p2, k), param3 = rep(p3, k),
      retracted = rep(retracted, k)
    )
  }
  cols <- lapply(FLAT_COLS, function(cn) unlist(lapply(parts, `[[`, cn), use.names = FALSE))
  names(cols) <- FLAT_COLS
  out <- as.data.frame(cols, stringsAsFactors = FALSE)
  out$element <- as.integer(out$element)
  out
}

# ---- mapping --------------------------------------------------------------

#' Decide what a file's `point` predictions become (precedent rule).
#'
#' Median if every point has a 0.5 quantile for the same unit and target and
#' matches it (relative tolerance `tol`). If no point has a 0.5 quantile, the
#' project default. Otherwise mean. One decision per forecast file.
#'
#' @return list(output_type, case) where case is "none", "all_match",
#'   "no_q50" or "mismatch".
resolve_point_type <- function(points, quantiles, no_median_default = "mean",
                               tol = 1e-6) {
  if (nrow(points) == 0L) return(list(output_type = NA_character_, case = "none"))
  q50 <- quantiles[!is.na(quantiles$quantile) & abs(quantiles$quantile - 0.5) < 1e-9, ,
                   drop = FALSE]
  key_p <- paste(points$unit, points$target, sep = "\r")
  key_q <- paste(q50$unit, q50$target, sep = "\r")
  q50v <- q50$value_num[match(key_p, key_q)]
  if (all(is.na(q50v))) {
    return(list(output_type = no_median_default, case = "no_q50"))
  }
  match_ok <- !is.na(q50v) & !is.na(points$value_num) &
    abs(points$value_num - q50v) <= tol * pmax(abs(points$value_num), 1)
  if (all(match_ok)) list(output_type = "median", case = "all_match")
  else list(output_type = "mean", case = "mismatch")
}

#' Map one flattened Zoltar forecast to hubverse model-output rows.
#'
#' @param flat output of flatten_forecast().
#' @param target_types named character vector, Zoltar target name -> Zoltar
#'   target type (continuous, discrete, nominal, binary, date).
#' @param unit_map output of parse_units(); rows with ok FALSE are unparsed.
#' @param round_id_value value of the round ID column (the timezero date).
#' @param round_id_col name of the round ID column.
#' @param no_median_default output type for points with no 0.5 quantile.
#' @param tol relative tolerance for point vs 0.5 quantile.
#' @param sample_group_cols NULL for marginal samples (ids unique within the
#'   file, one block per prediction element). Otherwise the output columns that
#'   stay fixed within one joint sample, e.g. c("target", "race"): draw j gets
#'   the id "<target>_<race>_<j>", shared by every location in that group.
#'   Zoltar stores draws in order, so this assumes draw j is the same
#'   simulation across units, which must be checked for each model.
#' @return list(
#'   out    = data.frame of hubverse rows (round ID, target, unit task IDs,
#'            output_type, output_type_id (character), value (double)),
#'   status = one row per prediction element: unit, target, class,
#'            output_type (NA if dropped), reason (NA if converted), n_rows,
#'   point_output_type, point_case)
zoltar_to_hubverse <- function(flat, target_types, unit_map, round_id_value,
                               round_id_col = "forecast_date",
                               no_median_default = "mean", tol = 1e-6,
                               sample_group_cols = NULL) {
  task_cols <- setdiff(names(unit_map), c("zoltar_unit", "ok"))
  numeric_types <- c("continuous", "discrete")
  categorical_types <- c("nominal", "binary")

  # One row per element for bookkeeping.
  el <- flat[!duplicated(flat$element),
             c("element", "unit", "target", "class", "retracted"), drop = FALSE]
  el$ttype <- unname(target_types[el$target])
  el$output_type <- rep(NA_character_, nrow(el))
  el$reason <- rep(NA_character_, nrow(el))
  um <- unit_map[match(el$unit, unit_map$zoltar_unit), , drop = FALSE]
  unit_ok <- !is.na(um$ok) & um$ok

  open <- function() is.na(el$reason) & is.na(el$output_type)
  drop_if <- function(cond, why) {
    sel <- cond & open()
    sel[is.na(sel)] <- FALSE
    el$reason[sel] <<- why
  }
  set_ot <- function(cond, ot) {
    sel <- cond & open()
    sel[is.na(sel)] <- FALSE
    el$output_type[sel] <<- ot
  }

  drop_if(el$retracted, "retracted")
  drop_if(is.na(el$ttype), "unknown_target")
  drop_if(!unit_ok, "unit_unparsed")
  drop_if(el$ttype == "date", "date_target_unsupported")
  drop_if(el$class == "named", "named_distribution")
  drop_if(el$class == "mode", "mode")
  drop_if(el$class == "point" & el$ttype %in% categorical_types, "point_categorical")
  drop_if(el$class == "median" & el$ttype %in% categorical_types, "median_categorical")
  drop_if(el$class == "mean" & el$ttype %in% categorical_types, "mean_categorical")
  drop_if(el$class == "quantile" & !el$ttype %in% numeric_types, "quantile_non_numeric")
  # Sample values are numbers in hubverse. Binary draws become 1 and 0 (below);
  # nominal draws (text) cannot be stored.
  drop_if(el$class == "sample" & el$ttype == "nominal", "sample_nominal")

  set_ot(el$class == "quantile", "quantile")
  set_ot(el$class == "bin", "pmf")
  set_ot(el$class == "mean", "mean")
  set_ot(el$class == "median", "median")
  set_ot(el$class == "sample", "sample")

  # Point predictions on numeric targets: one decision per file.
  pt_el <- el$element[el$class == "point" & open()]
  pts <- flat[flat$element %in% pt_el, , drop = FALSE]
  qel <- el$element[el$output_type %in% "quantile"]
  qs <- flat[flat$element %in% qel, , drop = FALSE]
  pr <- resolve_point_type(pts, qs, no_median_default, tol)
  if (length(pt_el)) {
    pot <- pr$output_type
    # A point that maps onto a class the file already has for the same unit
    # and target would duplicate rows. Keep the submitted class.
    has_same <- paste(el$unit, el$target, sep = "\r") %in%
      paste(el$unit[el$class == pot], el$target[el$class == pot], sep = "\r")
    sel_pt <- el$element %in% pt_el
    drop_if(sel_pt & has_same, paste0("point_duplicates_", pot))
    set_ot(sel_pt, pot)
  }
  if (any(open())) stop("internal: unclassified prediction elements", call. = FALSE)

  # Build output rows.
  keep <- flat[flat$element %in% el$element[!is.na(el$output_type)], , drop = FALSE]
  ot <- el$output_type[match(keep$element, el$element)]
  output_type_id <- rep(NA_character_, nrow(keep))
  value <- rep(NA_real_, nrow(keep))
  is_q <- ot == "quantile"
  output_type_id[is_q] <- id_chr(keep$quantile[is_q])
  value[is_q] <- keep$value_num[is_q]
  is_pmf <- ot == "pmf"
  output_type_id[is_pmf] <- keep$cat[is_pmf]
  value[is_pmf] <- keep$prob[is_pmf]
  is_pt <- ot %in% c("mean", "median")
  value[is_pt] <- keep$value_num[is_pt]
  is_s <- ot == "sample"
  if (any(is_s)) {
    value[is_s] <- keep$value_num[is_s]
    # Binary draws: true -> 1, false -> 0.
    bin_s <- is_s & unname(target_types[keep$target]) %in% "binary"
    value[bin_s] <- ifelse(keep$value_chr[bin_s] == "true", 1,
                           ifelse(keep$value_chr[bin_s] == "false", 0, NA_real_))
    if (is.null(sample_group_cols)) {
      # Marginal samples: ids unique within the file, one block per element.
      s_el <- keep$element[is_s]
      u <- unique(s_el)
      offset <- c(0L, cumsum(tabulate(match(s_el, u))))[match(s_el, u)]
      output_type_id[is_s] <- as.character(offset + keep$sample_idx[is_s])
    }
  }

  um_keep <- unit_map[match(keep$unit, unit_map$zoltar_unit), task_cols, drop = FALSE]
  out <- data.frame(rid = rep(round_id_value, nrow(keep)), stringsAsFactors = FALSE)
  names(out) <- round_id_col
  out$target <- keep$target
  for (tc in task_cols) out[[tc]] <- um_keep[[tc]]
  out$output_type <- ot
  out$output_type_id <- output_type_id
  out$value <- value
  if (any(is_s) && !is.null(sample_group_cols)) {
    # Joint samples: draw j shares one id across the columns not in the group
    # (here, locations). The group prefix keeps ids apart across model tasks,
    # which hubverse requires.
    out$output_type_id[is_s] <- paste(group_key(out[is_s, , drop = FALSE], sample_group_cols),
                                      keep$sample_idx[is_s], sep = "_")
    out$output_type_id[is_s] <- gsub("\r", "_", out$output_type_id[is_s])
  }
  rownames(out) <- NULL

  n_rows <- tabulate(match(keep$element, el$element), nbins = nrow(el))
  status <- data.frame(element = el$element, unit = el$unit, target = el$target,
                       class = el$class, output_type = el$output_type,
                       reason = el$reason, n_rows = n_rows,
                       stringsAsFactors = FALSE)
  list(out = out, status = status,
       point_output_type = pr$output_type, point_case = pr$case)
}

# ---- project rules applied after mapping ---------------------------------

#' Rescale numeric values for some models and targets, e.g. percent to
#' proportion. `rules` is a list of list(target, models, factor). pmf values
#' are never touched.
#' @return list(out, n) where n is the number of values changed.
rescale_values <- function(out, model_abbr, rules) {
  n <- 0L
  for (r in rules) {
    if (!model_abbr %in% r$models) next
    sel <- out$target == r$target & out$output_type %in% c("mean", "median", "quantile", "sample")
    out$value[sel] <- out$value[sel] * r$factor
    n <- n + sum(sel)
  }
  list(out = out, n = n)
}

#' Rescale pmf groups whose probabilities miss 1 by rounding.
#'
#' Groups off by more than `min_dev` and at most `max_dev` are divided by their
#' sum. Groups within `min_dev` (floating-point noise) are left as they are.
#' Groups off by more than `max_dev` are left alone and counted, since that
#' points to a real problem rather than rounding.
#' @return list(out, n_renormalised, max_dev_seen, n_too_far)
normalize_pmf <- function(out, task_cols, max_dev = 0.01, min_dev = 0) {
  p <- which(out$output_type == "pmf")
  if (!length(p)) return(list(out = out, n_renormalised = 0L, max_dev_seen = 0, n_too_far = 0L))
  key <- group_key(out[p, , drop = FALSE], task_cols)
  s <- tapply(out$value[p], key, sum)
  dev <- abs(s - 1)
  fix <- names(s)[dev > min_dev & dev <= max_dev]
  sel <- key %in% fix
  out$value[p[sel]] <- out$value[p[sel]] / unname(s[key[sel]])
  list(out = out, n_renormalised = length(fix), max_dev_seen = max(dev),
       n_too_far = sum(dev > max_dev))
}

#' Add categories a pmf left out, with probability 0.
#'
#' Zoltar bins often omit categories with zero probability. A group is filled
#' only when its listed probabilities already sum to 1 (within `tol`), so the
#' added zeros are exact. Groups that do not sum to 1 are left alone and
#' counted. `categories` is a named list, target -> all categories.
#' @return list(out, n_added, n_skipped)
complete_pmf <- function(out, task_cols, categories, tol = 1e-8) {
  p <- which(out$output_type == "pmf")
  if (!length(p)) return(list(out = out, n_added = 0L, n_skipped = 0L))
  pm <- out[p, , drop = FALSE]
  key <- group_key(pm, task_cols)
  add <- list()
  skipped <- 0L
  for (ix in split(seq_len(nrow(pm)), key)) {
    g <- pm[ix, , drop = FALSE]
    cats <- categories[[g$target[1]]]
    if (is.null(cats)) next
    miss <- setdiff(cats, g$output_type_id)
    if (!length(miss)) next
    if (abs(sum(g$value) - 1) > tol) {
      skipped <- skipped + 1L
      next
    }
    new <- g[rep(1L, length(miss)), , drop = FALSE]
    new$output_type_id <- miss
    new$value <- 0
    add[[length(add) + 1L]] <- new
  }
  n_added <- 0L
  if (length(add)) {
    add <- do.call(rbind, add)
    n_added <- nrow(add)
    out <- rbind(out, add)
    rownames(out) <- NULL
  }
  list(out = out, n_added = n_added, n_skipped = skipped)
}

#' Count numeric values (not pmf) outside the bounds given per target.
#' `bounds` is a named list, target -> c(min, max).
check_value_bounds <- function(out, bounds) {
  num <- out$output_type %in% c("mean", "median", "quantile", "sample")
  res <- vapply(names(bounds), function(t) {
    sel <- num & out$target == t
    b <- bounds[[t]]
    sum(out$value[sel] < b[1] | out$value[sel] > b[2], na.rm = TRUE) + sum(is.na(out$value[sel]))
  }, integer(1))
  res[res > 0]
}

# ---- checks used by the archive validator (06) ----------------------------

# One string key per row from the given columns.
group_key <- function(df, cols) {
  if (!length(cols)) return(rep("all", nrow(df)))
  do.call(paste, c(lapply(cols, function(cn) as.character(df[[cn]])), sep = "\r"))
}

#' pmf groups whose probabilities do not sum to 1 within `tol`.
check_pmf_sums <- function(out, task_cols, tol = 1e-6) {
  p <- out[out$output_type == "pmf", , drop = FALSE]
  if (!nrow(p)) return(data.frame(group = character(), sum = numeric()))
  s <- tapply(p$value, group_key(p, task_cols), sum)
  bad <- abs(s - 1) > tol
  data.frame(group = gsub("\r", " | ", names(s)[bad]), sum = unname(s[bad]),
             stringsAsFactors = FALSE)
}

#' Quantile groups whose values decrease as the level increases.
check_quantiles_monotone <- function(out, task_cols, tol = 1e-9) {
  q <- out[out$output_type == "quantile", , drop = FALSE]
  if (!nrow(q)) return(character())
  key <- group_key(q, task_cols)
  lev <- as.numeric(q$output_type_id)
  bad <- vapply(split(seq_len(nrow(q)), key), function(ix) {
    o <- ix[order(lev[ix])]
    any(diff(q$value[o]) < -tol)
  }, logical(1))
  gsub("\r", " | ", names(bad)[bad])
}

#' Number of rows that repeat the same task IDs, output type and output type ID.
check_rows_unique <- function(out, task_cols) {
  key <- group_key(out, c(task_cols, "output_type", "output_type_id"))
  sum(duplicated(key))
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a
