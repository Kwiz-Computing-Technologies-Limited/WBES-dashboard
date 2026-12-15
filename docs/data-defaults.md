# WBES dashboard: the defaults applied

Jean approved the plan in `docs/informal-sector-review.md` on 8 December 2026: "Wbes updates approved with the defaults you chose and the plan." This page records each default as it is built, phase by phase, so anyone reading a figure can see how it was made. It holds no data.

## Rules for every page

| Rule | What it means | Where in the code |
|---|---|---|
| At least 30 respondents | A figure is shown only when at least 30 firms (or informal businesses) answered the question behind it. Fewer, and the figure is blank. The count is per question, not per survey. | `min_respondents()` in `app/logic/indicator_methods.R`, applied in `group_means()` (`app/logic/firm_aggregates.R`) |
| Aggregates only in public | The public repository and the site carry aggregate tables only. Raw World Bank files and the firm-level table stay in the private Modal Volume `wbes-data`. | `deploy/modal/wbes_build.py`, `deploy/modal/wbes_modal.py` |
| One definition in both data modes | The public copy (aggregated mode) works each figure out as the firm data does: survey-weighted means from at least 30 firms that answered, counted over the published cells. Its gaps are only what disclosure control leaves out (firms in groups of fewer than 5, answers given by fewer than 5 firms of a group, and the firms a sector or size breakdown withholds), and a line under the headline figures says so. A median cannot be worked out from grouped means: the public tables carry the firm-level medians (the same ones the committed `data/processed` tables hold), and a view worked out from the cells (a sector or size filter, All Years) shows a median as N/A, with a line saying why; never a mean in its place. | `build_public_set()` and `aggregate_cells()` in `app/logic/public_data.R`, `mode_notes()` in `app/logic/view_figures.R`; checked by `tests/testthat/test-mode_parity.R` and, on the full data in the gate, `test-mode_parity_live.R` |

## Phase 1: the formal Enterprise Surveys, November 2026 release

| Default | Detail |
|---|---|
| Data release | The dashboard is rebuilt from the Indicators Database, Global Methodology, of 11 November 2026 (it was the 15 December 2025 release). Everything is rebuilt, not only the new columns, because the release also corrects how outage duration (in3) is computed and adds newer surveys. |
| Medians where the World Bank publishes medians | Outage duration (in3), losses from outages (in4), days to a water connection (in5) and days to an internet connection (in22) are survey-weighted medians, as on enterprisesurveys.org. The median follows Stata's rule for analytic weights (the first value whose running weight reaches half the total; the average of two values on an exact tie). Every other figure is a survey-weighted mean. |
| Averages next to medians | Where a median is 0 because most firms had no outage, the Infrastructure page shows the World Bank's average loss among firms that had outages (in4_c), labelled as such, with the median in the hover. The matching average outage duration among firms with outages (in3_c) is in the data as well. |
| Water kept apart | Older surveys asked manufacturers only about water shortages (in17, in6, in7); surveys from 2023 onwards ask every firm (in18, in19, in20). They are now separate indicators: "water shortages, all firms (surveys from 2023)" and "water shortages, manufacturers (older surveys)". Before, one column held either. |
| Follow-up weights | In six 2023 surveys (Bangladesh, Indonesia, Iraq, Madagascar, Peru, Timor-Leste) some newer questions were asked in a follow-up round. Firms answering them carry the follow-up weight the World Bank provides (in18 to in20: wt_5b; in21: wt_4a; in22: wt_5c; fin27: wt_5a). |
| Gaps filled | Losses from outages (in4, in4_c), firms that did not need a loan (fin20), firms put off by loan terms (fin26), days to a loan decision (fin27), bribery depth (graft2), and gifts expected in meetings with tax officials, "to get things done", for an electrical connection and for an operating licence (corr1, corr4, corr6, corr10). Registered firms' view of informal competition (infor1, infor2, obst12) is built too, for the comparison view in phase 3. |
| Still not in this data | The separate reasons for not applying for a loan (only "no need" and "put off by terms" exist as indicators) and internet access and email use. |
| Newer questions | Questions marked B-READY by the World Bank (for example days to a loan decision, internet disruptions, water shortages for all firms) exist only in surveys from 2023 onwards; their captions say so and they have no earlier trend. |
| Regional averages | Simple averages of each economy's latest figure, as the World Bank computes them (unchanged). |
| Text encoding | Stata 14 and later files are read as UTF-8, earlier ones as latin1, so names such as Côte d'Ivoire and São Tomé and Príncipe read correctly. |

## Phase 2: the informal sector

| Default | Detail |
|---|---|
| Source | The World Bank's Informal Sector Enterprise Surveys combined raw database of 20 November 2026: 22 surveys, 21 economies, 78 cities, 2017 to 2026. Built on Modal next to the raw file (`scripts/build_informal.R`, `modal run deploy/modal/wbes_build.py --step informal`); only aggregate tables come back. |
| Separate tables | `informal_surveys`, `informal_cities` and `informal_estimates` are their own tables. They never join, average or add to the formal country tables; the pages sit under their own "Informal Sector" menu. |
| Weight | `wweak` (all refusals counted as informal), the World Bank's own choice since May 2025. Mozambique 2018 and Zimbabwe 2017 carry only `wmedian`, which they use. 21 interviews in Sao Tome and Principe 2026 have no weight and are left out. |
| Geography | Each figure names a city, or "All surveyed cities" for a survey's cities together. No figure is presented as a country's. |
| Uncertainty | Standard errors come from the survey design: strata within each city, clusters of blocks (`id_cluster`, or the block `id_square` where a survey has no clusters), Taylor linearisation, checked against R's survey package at every build. Every share has a 95% confidence interval. Zimbabwe 2017 has no block or cluster identifiers, so its intervals treat each interview as its own unit and are too narrow. |
| Publishing | A figure needs at least 30 businesses that answered and an effective sample (after weighting) of at least 30; it is flagged "low precision" (pale bars) when the effective sample is below 50. |
| Recoding | Answers 1 are yes and 2 no; "don't know", refusals and "not applicable" are missing. Shares conditional on a filter question say so: grid connection among businesses that need electricity, outages among those on the grid, water shortages among water users, mobile money uses among users, reasons among businesses that did not apply for a loan. |
| Breakdowns | Activity (makes goods, resells, provides services), owner's gender, and size band (1, 2, 3 to 4, 5 or more people). The formal firm-size classes do not apply: almost every informal business is below the smallest formal class. |
| Sidebar filters | Region, Income Group and Survey Year apply to the informal pages (Latest Year keeps each economy's most recent survey, so Lao PDR 2026 and not 2019 unless All Years or 2019 is chosen); Sector and Firm Size belong to the formal surveys and are greyed out while an informal page is open. |
| Headline tiles | The Overview's "typical survey" tiles are the median of the surveys' own figures (each survey's cities together), with the number of surveys that asked. |
| Tests next to the data | `modal run deploy/modal/wbes_build.py --step tests` runs the full suite on Modal with the private firm table from the Volume, so a laptop short of memory need not. The PR gate still runs the suite on its own side before a hand-over. |

## Phase 3: the remaining views and the side-by-side comparison

| Default | Detail |
|---|---|
| Matched questions only | Formal and informal figures meet only on the "Formal and Informal, Side by Side" page, for seven questions whose wording is the same or close: bank account (fin15), woman among the owners (gend1), did not apply because no loan was needed (fin20), put off by procedures, rates or guarantees (fin26), supplier or customer credit (fin22), bought equipment (perf4), sells on credit (fin18 above 0). Each carries a note on how its wording differs. |
| Same city where possible | Where the formal survey is stratified by the surveyed city (23 cities, such as Kabul, Dhaka, Phnom Penh, Kinshasa, Lima, Dar es Salaam, Lusaka and Harare), the informal city is compared with registered firms in that city or its metropolitan region. Otherwise a survey's cities together are compared with the formal national figure, marked "national", with small firms (5 to 19 workers) as a third bar. |
| At most two years apart | The formal survey of the same economy closest in time is used. Further than two years apart, the page says "too far apart" and shows nothing (Somalia 2019, Sudan 2022 and Yemen 2026). |
| Never combined | The two populations are never added, averaged or ranked together; the comparison table (`informal_pairs`) has no combined column. Formal figures there need 30 firms, as everywhere. |
| Registered firms on informality | The same page shows, from the formal surveys only, the share of registered firms competing with informal firms, calling them a major constraint, and calling them the biggest obstacle, for the economy and its region (each economy once). |
| Benchmarks | Cities are compared with cities, or surveys (each its cities together) with surveys, always labelled with the survey year. |
| Why stay informal | Reasons for not registering and expected benefits of registering (asked in about half the surveys), prices against registered businesses, and bribes to stay in business. Owners could give several reasons, so rows do not add to 100%. |
| Data Quality and About | The Data Quality page lists the known issues in the World Bank's informal file and each city's effective sample; About describes the informal source. |
| Mobile view | The Domains tab has an Informal Sector panel: coverage, and bank accounts survey by survey with intervals. |
