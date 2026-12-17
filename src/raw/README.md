# Raw sources for the target data

`src/07_build_target_data.R` reads these files. Each is a plain extract of an official source, checked against totals in the same source.

| File | Source | Checks |
| --- | --- | --- |
| `fec-2020-president-by-state.csv` | FEC, *Federal Elections 2020*, table "2020 Presidential Electoral and Popular Vote" (PDF page 7, Excel sheet "3. Table 2 Electoral & Pop Vote"). Parsed from the PDF text | Rows add up to the FEC national totals, 81,283,501 Biden and 74,223,975 Trump, and to 306 and 232 electoral votes |
| `fec-2020-senate-dem-rep-candidates.csv` | FEC, *Federal Elections 2020*, Excel sheet "12. US Senate Results by State". Rows for every Democratic and Republican candidate with general or runoff votes, with the FEC columns `GENERAL VOTES`, `GE RUNOFF ELECTION VOTES (GA, LA)` and `GE WINNER INDICATOR`. Names are spelled as in the FEC file | Votes by party equal the general election columns of the FEC table "2020 Votes Cast for the U.S. Senate by Party", 46,771,388 Democratic and 48,556,925 Republican (Georgia counts both races and both runoffs there) |
| `ascertainment-2020-me-ne-districts.csv` | 2020 Certificates of Ascertainment for [Maine](https://www.archives.gov/files/electoral-college/2020/ascertainment-maine.pdf) (signed November 23, 2020) and [Nebraska](https://www.archives.gov/files/electoral-college/2020/ascertainment-nebraska.pdf) (signed November 30, 2020), National Archives. Votes for each party's district elector | Districts add up to the FEC statewide totals for Biden and Trump |

## FEC files

*Federal Elections 2020: Election Results for the U.S. President, the U.S. Senate and the U.S. House of Representatives*, Federal Election Commission, October 2022. The FEC compiles it from the certified results of each state's election officials. It is a US government work in the public domain.

- Page: https://www.fec.gov/introduction-campaign-finance/election-results-and-voting-information/federal-elections-2020/
- PDF: https://www.fec.gov/documents/4227/federalelections2020.pdf
- Excel: https://www.fec.gov/documents/4228/federalelections2020.xlsx, 6,251,110 bytes, SHA256 `5073b6d2c76c86c941508dfb1a11cc497e8529b0068c5132aceb0f385c19352e`, last modified December 19, 2022

All three sources were accessed on 2026-12-16. The Excel file is not kept here. To check the extract, download it and compare the hash.
