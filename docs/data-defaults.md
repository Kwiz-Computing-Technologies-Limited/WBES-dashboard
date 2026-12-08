# WBES dashboard: the defaults applied

Jean approved the plan in `docs/informal-sector-review.md` on 8 December 2026: "Wbes updates approved with the defaults you chose and the plan." This page records each default as it is built, phase by phase, so anyone reading a figure can see how it was made. It holds no data.

## Rules for every page

| Rule | What it means | Where in the code |
|---|---|---|
| At least 30 respondents | A figure is shown only when at least 30 firms (or informal businesses) answered the question behind it. Fewer, and the figure is blank. The count is per question, not per survey. | `min_respondents()` in `app/logic/indicator_methods.R`, applied in `group_means()` (`app/logic/firm_aggregates.R`) |
| Aggregates only in public | The public repository and the site carry aggregate tables only. Raw World Bank files and the firm-level table stay in the private Modal Volume `wbes-data`. | `deploy/modal/wbes_build.py`, `deploy/modal/wbes_modal.py` |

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
