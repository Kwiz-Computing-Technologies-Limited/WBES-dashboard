# Informal Sector Surveys and the Indicators Database: Review for the WBES Dashboard

Prepared by Kwiz Computing Technologies (KCT) for Jean, 8 December 2026. This document holds descriptions and aggregate figures only. No survey records, microdata or files from the zip are in this repository.

## Summary

Jean asked for two things. First, a review of the informal sector surveys in the zip: are the questions the same as in the formal Enterprise Surveys, so that the same dashboard views work, or do they need their own views? Second, a way to fill the indicators that the dashboard marks "not in this data". These are the short answers.

1. **What the zip holds.** Two Stata files, each with a PDF description:
   - The Informal Sector Enterprise Surveys combined raw database (20 November 2026): 64,211 interviews with unregistered businesses in 78 cities of 21 economies, fieldwork 2017 to 2026.
   - The Enterprise Surveys Indicators Database, Global Methodology (11 November 2026): 292,314 registered firms, 471 surveys, 181 economies. This is a newer release of the file the dashboard already uses (15 December 2025).
2. **The questions are not the same.** The informal questionnaire was written for unregistered, mostly one-person businesses. It uses shorter recall periods (last month, not last fiscal year), plain yes or no questions, and no obstacle ratings. About ten questions are close enough to the formal ones to compare. Most informal questions have no formal counterpart, and most formal indicators (obstacles, crime, exports, productivity) were never asked informally.
3. **The samples are not the same.** Formal surveys draw registered establishments with five or more workers from official lists, nationally. Informal surveys map city blocks on a grid, list every informal business found and interview a random selection. Informal figures describe the surveyed cities, not the country.
4. **Weights matter.** Informal figures must use the survey weights. Ignoring them moves results by up to 30 percentage points. Choosing between the three informal weights moves them by 5 points at most. We recommend the weak weight, which the World Bank has used since May 2025.
5. **No existing view works unchanged for informal data.** Every page is built on national figures, formal indicator codes, firm-size classes and obstacle questions. Infrastructure, Access to Finance, Workforce, Cross-Country and Cross-Sector can be reused as templates with informal indicators. Size, Cross-Regional, Crime and Performance cannot. Informal data needs its own views: an overview, a city profile, finance and mobile money, and why businesses stay informal.
6. **Side by side, yes; mixed, never.** Formal and informal figures may sit next to each other in one dedicated comparison view, with these rules:
   - only for matched questions;
   - in the same city where possible;
   - survey years no more than two years apart;
   - each population labelled.
   They must never be averaged, summed, ranked together or shown on the existing formal pages. The populations are separate by definition and the designs and questions differ.
7. **The Indicators Database fills most gaps.** It covers losses due to power outages, firms not needing a loan, firms put off by loan terms, days to a loan decision, bribery depth, and gifts expected for tax meetings, licences and connections. It is the same source and method the dashboard already uses, so nothing is mixed. Two items stay unavailable: the separate reasons for not applying for a loan, and internet access and email use.
8. **Three method fixes come with it:**
   - Show medians where the World Bank publishes medians. Outage duration, outage losses and days to a connection are medians; the dashboard shows means today.
   - Stop merging manufacturing-only water indicators from older surveys with the all-firm versions from 2023 onwards.
   - Rebuild everything from the 2026 release, which corrects outage duration and adds newer surveys for 47 economies, 8 of them new to the dashboard.
9. **Plan and effort.** Three phases of about 24 to 27 working days in total, starting with the formal upgrade (about one week), then the informal pipeline and views. The raw files stay in a private Modal Volume. The public dashboard shows aggregates only.
10. **Decisions for Jean** are in Section 6: where informal pages live, the weight, the level of geography, the comparison view, the formal upgrade, medians, and two data checks with the World Bank.

## 1. What is in the zip

The zip, `assets-download.zip` (76.8 MB), holds two folders, and each folder holds one more zip. We downloaded it straight into a private Modal Volume and unpacked and converted it there. Nothing was saved on the Mac. Its SHA-256 checksum, for checking that a later copy is the same file:

`73cf1b25baf002b3754a068dd6a198c5c68ed89bfdf18bd3105f12cee8c58cda`

| File | What it is | Coverage | Size and format | Documentation in the zip |
|---|---|---|---|---|
| `Informal-Sector-Enterprise-Surveys-Combined-Raw-Database_November_20_2026.dta` | Harmonised raw answers from every Informal Sector Enterprise Survey, one row per interview | 22 surveys, 21 economies, 78 cities, fieldwork 2017 to 2026; 64,211 interviews, 165 variables | 40.8 MB Stata (3.3 MB as compressed Parquet) | `Informal Sector Enterprise Surveys Raw Database Description.pdf` (7 pages): sampling method, the three weights, how questions were harmonised, identifiers. No questionnaire: it points to each country survey's own documentation. |
| `WBES-Indicators-Database-Global-Methodology_November_11_2026.dta` | The Enterprise Surveys indicators computed for every firm, one row per firm | 471 surveys, 181 economies, 2006 to 2026; 292,314 firms, 293 variables | 763 MB Stata (28.9 MB as compressed Parquet) | `Indicator-Description.pdf` (about 300 pages, dated 26 October 2026): every indicator's definition, the questions behind it, whether it is a mean or a median, and its change history. |

Not in the zip:
- the questionnaires of the individual informal surveys;
- the World Bank's own informal indicators and city profiles;
- the raw formal survey files (the answers behind the indicators);
- the new Jobs indicators, which the World Bank publishes only as country aggregates.

So any formal question that is not already an indicator cannot be added from this zip.

### 1.1 The informal surveys

Table 1 lists the 22 surveys. The last column is the sum of the survey weights. It estimates how many informal businesses operate in the surveyed cities: about 338,000 in Dar es Salaam, for example.

**Table 1. Informal Sector Enterprise Surveys in the zip**

| Survey | Cities | Interviews | Fieldwork | Weight used | Estimated informal businesses in these cities |
|---|---|---:|---|---|---:|
| Zimbabwe 2017 | Harare | 515 | 2017 | wmedian | 18,116 |
| Mozambique 2018 | Beira; Maputo; Nampula | 548 | 2018 | wmedian | 145,356 |
| Lao PDR 2019 | Pakse; Vientiane | 361 | 2019 | wweak | 30,519 |
| Somalia 2019 | Bosaso; Mogadishu | 491 | 2019 to 2020 | wweak | 19,902 |
| Zambia 2020 | Kitwe; Lusaka; Ndola | 914 | 2019 to 2020 | wweak | 92,323 |
| Iraq 2021 | Baghdad; Basrah; Najaf; Sulaymaniyah | 1,996 | 2021 to 2022 | wweak | 110,543 |
| Bangladesh 2022 | Chittagong MA; Cox's Bazar; Dhaka MA | 3,775 | 2022 | wweak | 519,642 |
| Ghana 2022 | Accra; Kumasi; Tamale | 4,571 | 2022 | wweak | 257,589 |
| India 2022 | Hyderabad; Jaipur; Kochi; Ludhiana; Mumbai; Sehore; Surat; Tezpur; Varanasi | 10,672 | 2021 to 2022 | wweak | 267,732 |
| Peru 2022 | Lima; Trujillo | 1,640 | 2022 | wweak | 189,095 |
| Sudan 2022 | Khartoum; Omdurman; Port Sudan | 1,410 | 2022 to 2023 | wweak | 188,018 |
| Central African Republic 2023 | Bangui; Berberati | 1,727 | 2022 to 2023 | wweak | 85,640 |
| Indonesia 2023 | Denpasar (Bali); Jakarta DKI (Java); Makassar (Sulawesi); Medan (Sumatra); Pontianak (Kalimantan); Surabaya (Java) | 5,352 | 2023 to 2024 | wweak | 474,245 |
| Tanzania 2023 | Dar es Salaam | 3,105 | 2023 to 2024 | wweak | 337,844 |
| Cambodia 2024 | Battambang; Phnom Penh; Siemreap; Sihanoukville | 1,759 | 2024 | wweak | 394,330 |
| Congo, Dem. Rep. 2024 | Bukavu; Bunia; Goma; Kananga; Kinshasa; Kisangani; Lubumbashi; Matadi; Mbuji-Mayi | 13,410 | 2024 to 2025 | wweak | 473,755 |
| Nepal 2024 | Biratnagar; Birgunj; Butwal; Dhankuta; Janakpur; Kathmandu; Nepalgunj; Pokhara | 2,535 | 2024 to 2025 | wweak | 176,550 |
| Afghanistan 2025 | Herat; Jalalabad; Kabul; Kandahar; Mazar-E-Sharif | 3,411 | 2025 to 2026 | wweak | 149,334 |
| Lao PDR 2026 | Pakse; Vientiane | 1,191 | 2026 | wweak | 45,424 |
| Sao Tome and Principe 2026 | STP (so named in the file) | 535 | 2025 to 2026 | wweak | 4,832 |
| Sri Lanka 2026 | Batticaloa; Colombo; Gampaha; Jaffna; Kandy; Matara | 2,913 | 2026 | wweak | 90,751 |
| Yemen, Rep. 2026 | Aden | 1,380 | 2026 | wweak | 31,684 |

![Figure 1. Informal surveys by size and number of cities](informal-sector-review/fig1_coverage.png)

Points to note:
- Kenya has no informal survey in this release.
- Lao PDR is the only economy surveyed twice (2019 and 2026, the same two cities), so it is the only one where a trend is possible.
- Fieldwork often crosses a calendar year. We label each survey by the year the World Bank gives it.
- Ten of the 21 economies are in Sub-Saharan Africa: the Central African Republic, the Democratic Republic of Congo, Ghana, Mozambique, Sao Tome and Principe, Somalia, Sudan, Tanzania, Zambia and Zimbabwe.
- Four are in South Asia (Bangladesh, India, Nepal, Sri Lanka) and three in East Asia (Cambodia, Indonesia, Lao PDR).
- Three are in the World Bank's Middle East, North Africa, Afghanistan and Pakistan region (Afghanistan, Iraq, Yemen), and one, Peru, is in Latin America.

### 1.2 The Indicators Database

This is a newer release of the dashboard's own source. The live site was built from the 15 December 2025 release: 258,638 firms, 173 economies, 426 surveys. The 11 November 2026 release in the zip adds:
- 8 economies new to the dashboard: Australia, Japan, Kiribati, Maldives, Norway, Oman, Qatar and Switzerland;
- a newer latest survey for 47 economies in all. Among them are Afghanistan 2025 (the previous latest was 2014), Brazil 2025 (2009), India 2025 (2022), Egypt 2025, Zambia 2025 and Zimbabwe 2025;
- a correction to how outage duration (`in3`) combines hours and minutes, dated 26 October 2026, so existing figures change too.

## 2. Formal and informal surveys compared

### 2.1 Who is counted

| | Formal Enterprise Surveys (Global Methodology) | Informal Sector Enterprise Surveys |
|---|---|---|
| Unit | An establishment of a registered firm | An unregistered business or activity |
| Size | Five or more full-time workers. "Small" is 5 to 19, "medium" 20 to 99, "large" 100 or more. | No floor. The median business has one person working (2 in seven surveys); 34% to 72% are one-person; only 1% to 10% have five or more people (under 1% in Nepal). |
| Sectors | Manufacturing, services, transport and construction. Utilities, government, health and finance are excluded. | Making goods, reselling goods, or providing services, including street food, hawking and home-based work. |
| Registration | Registered by definition | Screened as unregistered. Under 1.5% report registration with the main agency in every survey, and 0% in 20 of 22. |
| Where | The main business centres of the country, sampled by region | Named cities only. The sample represents each city, not the country. |

Owners and premises differ too, by survey:
- between 6% and 57% of informal businesses are run from home;
- women own between 3% (Afghanistan) and 85% (Lao PDR 2026) of them;
- between 4% and 55% have a bank account for the business (81% in Lao PDR 2026, a figure to check).

Table 2 gives a profile. These are populations that do not overlap: an informal business is never in the formal sample, and the reverse is also true.

**Table 2. Informal businesses at a glance (survey-weighted, surveyed cities combined)**

| Survey | Median people working | One person (%) | Run from home (%) | Woman owner (%) | Bank account (%) | Mobile money (%) | Has a loan (%) | On the grid* (%) | Written records (%) | Pays bribes to operate (%) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Zimbabwe 2017 | 1 | 58 | n.a. | n.a. | 11 | 48 | 2 | 57 | n.a. | 23 |
| Mozambique 2018 | 1 | 59 | 45 | 51 | 10 | 41 | 10 | 78 | 10 | 5 |
| Lao PDR 2019 | 2 | 40 | 16 | 73 | 5 | 3 | 10 | 85 | 7 | 1 |
| Somalia 2019 | 2 | 45 | 57 | 60 | 23 | 81 | 16 | 83 | 16 | 10 |
| Zambia 2020 | 2 | 47 | 40 | 57 | 13 | 43 | 5 | 85 | 13 | 7 |
| Iraq 2021 | 2 | 34 | 27 | 7 | 10 | 7 | 26 | 83 | 43 | 24 |
| Bangladesh 2022 | 1 | 53 | 9 | 10 | 17 | 27 | 27 | 75 | 26 | 6 |
| Ghana 2022 | 1 | 55 | 13 | 66 | 30 | 50 | 8 | 94 | 19 | 2 |
| India 2022 | 1 | 60 | 14 | 11 | 37 | 45 | 12 | 86 | 31 | 25 |
| Peru 2022 | 1 | 68 | 46 | 68 | 15 | 29 | 13 | 94 | 21 | 9 |
| Sudan 2022 | 2 | 49 | 38 | 22 | 28 | 31 | 40 | 87 | 20 | 13 |
| Central African Republic 2023 | 1 | 67 | 57 | 57 | 5 | 9 | 4 | 42 | 4 | 11 |
| Indonesia 2023 | 1 | 63 | 36 | 56 | 28 | 6 | 12 | 95 | 17 | 3 |
| Tanzania 2023 | 1 | 61 | 16 | 52 | 11 | 21 | 8 | 60 | 25 | 3 |
| Cambodia 2024 | 1 | 59 | 50 | 66 | 55 | 55 | 5 | 94 | 30 | 2 |
| Congo, Dem. Rep. 2024 | 1 | 62 | 32 | 60 | 7 | 21 | 5 | 68 | 11 | 11 |
| Nepal 2024 | 1 | 53 | 32 | 49 | 46 | n.a. | 19 | 97 | 13 | 3 |
| Afghanistan 2025 | 2 | 49 | 6 | 3 | 4 | n.a. | 25 | 77 | 33 | 1 |
| Lao PDR 2026 | 1 | 54 | 50 | 85 | 81 | n.a. | 9 | 96 | 13 | 3 |
| Sao Tome and Principe 2026 | 1 | 72 | 34 | 81 | 6 | n.a. | 3 | 86 | 12 | 3 |
| Sri Lanka 2026 | 1 | 64 | 41 | 38 | 31 | 7 | 21 | 96 | 36 | 1 |
| Yemen, Rep. 2026 | 2 | 47 | 33 | 38 | 32 | n.a. | 30 | 80 | 28 | 14 |

\* Share connected to the grid among businesses that need electricity. "n.a." means the question was not asked, or fewer than 30 businesses answered.

### 2.2 Sampling design

| | Formal | Informal |
|---|---|---|
| Frame | A list of registered establishments, usually from an official business register | No list exists. The city is covered with a grid of equal blocks. |
| Selection | Stratified random sampling by sector, size and region, one stage | Two stages, both random. First, a random set of blocks, within five block types (residential, commercial or industrial, mixed, market centre, open area); blocks next to busy ones are added in turn ("adaptive cluster sampling"). Second, a random set of the listed businesses in each block. |
| Representative of | The country's formal private sector, and each stratum (sector, size, region) | Informal businesses in each surveyed city |
| Design variables | `strata` (and the firm as the unit) | `strata` within each city, `id_square` (block) and `id_cluster` (network of blocks) |
| Sample size | 65 to 10,479 firms per survey (median 378) | 88 to 3,768 interviews per city |

The informal design is clustered. Businesses in the same block resemble each other, and the adaptive step gives very unequal weights. The unequal weights alone cut the effective sample to about a third in a typical city: the median ratio of effective to actual sample size is 0.37. In seven cities the effective sample is below 50:
- Kandahar (40 of 725 interviews);
- Sehore (29 of 536);
- Pakse 2019 (36 of 88);
- Vientiane 2019 (43 of 273);
- Beira (33 of 156);
- Dhankuta (24 of 114);
- Matara (24 of 118).

Standard errors must therefore reflect strata and clusters. City figures with small effective samples should be flagged or hidden.

### 2.3 Weights and how to use them

**Informal.** Each interview carries three weights. They differ in how refusals and businesses that could not be reached are counted when estimating how many informal businesses a block holds:

| Weight | Counts as informal |
|---|---|
| `wstrict` | Confirmed informal businesses only |
| `wmedian` | Confirmed informal businesses, plus refusals with no sign or permit on display |
| `wweak` | Confirmed informal businesses and all refusals |

The World Bank has computed all its informal indicators with `wweak` since May 2025. Mozambique 2018 and Zimbabwe 2017 carry only `wmedian`.

How to use them:
- **Shares and averages:** the weighted mean over the businesses that answered.
- **Totals:** the sum of weights estimates the number of informal businesses in a city. It can be added across the cities of one survey ("surveyed cities combined") but never across countries.
- **Uncertainty:** standard errors from a design with strata (city by stratum) and clusters (`id_cluster`, or `id_square` where clusters are missing), weighted by `wweak`.

Our checks (Figure 4):
- **Weighting matters.** Unweighted shares differ from weighted ones by a median of 1 to 5 points, depending on the indicator, and by up to 30 points (home-based businesses in Lao PDR 2026, 20% unweighted against 50% weighted).
- **The choice of weight matters little.** The three weights give results within about half a point of each other in a typical survey, and within 5 points at most.
- **Two anomalies to raise with the World Bank:**
  - In Yemen 2026 and Sao Tome and Principe 2026, `wweak` is lower than `wmedian` for 1,366 of 1,380 and 437 of 535 interviews. The documentation says the weak weight is never lower than the median weight.
  - Also in Sao Tome and Principe, 21 interviews have no weight at all.
- **No clusters for Zimbabwe 2017.** The file has no block or cluster identifiers, so standard errors there will understate the uncertainty.

![Figure 4. Weighted and unweighted estimates](informal-sector-review/fig4_weights.png)

**Formal.** One weight, `wt`, with strata in `strata`. Weighted means (or weighted medians where the World Bank uses them) over firms that answered. An indicator needs more than five observations. Regional averages are simple averages of each economy's latest estimate, which the dashboard already does. Six economies' 2023 follow-up modules (Bangladesh, Indonesia, Iraq, Madagascar, Peru, Timor-Leste) carry their own weights (`wt_*_followups`). The ETL must use them for the variables those modules collected.

### 2.4 Questions: what overlaps and what is unique

The informal database keeps a question only where its wording was the same, or nearly the same, in every survey that asked it. About 60 substantive questions were asked in every survey from 2019 onwards, about 25 more in most, and about 55 in only a few. The formal Indicators Database holds indicators, not raw answers, so the comparison below is between each informal question and the formal indicator built from the matching formal question.

| Topic | Informal question | Formal indicator | Verdict |
|---|---|---|---|
| Bank account | k10: has a bank account to run this business | fin15: has a checking or savings account | **Comparable**, with labels |
| Applied for a loan | k17: applied for any loan in the last year | K.16 inside fin20 and fin26 (last fiscal year) | **Comparable** |
| No need for a loan | k18 = 1 among non-applicants, over all businesses | fin20, same construction | **Comparable** |
| Put off by loan terms | k18 = complex procedures, high interest, no guarantee | fin26 = complex procedures, rates, collateral | **Close.** Formal also lists loan size and "would not be approved"; informal adds "not registered" (0% to 14% of non-applicants). |
| Has a loan | k12: has a loan for the business, from any source | fin14: loan or credit line from a financial institution | Not comparable (source differs) |
| Woman owner | b2a: the owner is a woman | gend1: any woman among the owners | **Close** for one-owner businesses, which most informal ones are |
| Supplier or customer credit | k3b: bought inputs on credit or received advances | fin22: used supplier or customer credit for working capital | **Close** |
| Bought equipment | k6: bought machinery, equipment or vehicles | perf4: bought fixed assets | **Close** |
| Sales on credit | k5: sold on credit (yes or no) | fin18: share of sales on credit | Close if fin18 is turned into "any sales on credit" |
| Sector | a41a: making goods, reselling, services | sector_3: manufacturing, retail, other services | **Close.** Informal food stalls count as reselling. |
| Power outages | c32: outage last month, if on the grid | in16: outage in the last fiscal year, all firms | Not comparable (period and base) |
| Water shortages | c39: shortage last month, if water is used | in17, in18: shortage in the last fiscal year | Not comparable |
| Workers | sc2, l1a, l1b, l2: people who worked last month, paid, unpaid and family | wk14: permanent and temporary employees | Not comparable |
| Women workers | l6: women who worked last month | gend2: share of permanent full-time workers | Not comparable |
| Bribes | r5: must give gifts or bribes to stay in business | graft3: bribe requests in six transactions; corr4 | Not comparable |
| Phones and computers | c42c, c42a | t5: own website | Not comparable |
| Sales and profit | d4 to d10, n7, n7a: last month, local currency | perf1 to perf3: annual real growth | Not comparable |
| Business practices | ir1 to ir10: marketing, records, budgets, targets | mgmt1 to mgmt9 (manufacturing), t2 (audited accounts) | Not comparable |
| Obstacles | Not asked | "Major or very severe constraint" for 15 areas, and the biggest obstacle | Formal only |
| Crime, exports, trade, licences, taxes, courts, innovation | Not asked | Many indicators | Formal only |

**Unique to the informal surveys:**
- the owner's age, experience, schooling, household, migration, past and current wage jobs, why they started and how they funded the start;
- premises: home, fixed site, stall or hawker, and why home-based;
- choice of location, ownership and rent;
- seven uses of mobile money;
- day-to-day finance from moneylenders, microfinance, banks or friends;
- the source of the latest loan and whether it needed a guarantee;
- contracts with customers and suppliers;
- marketing, record keeping, budgets and stock-outs;
- monthly sales in a normal, slow and busy month, months open and hours;
- profit or loss;
- unpaid and family labour, and workers' literacy and computer skills;
- reasons for not registering and the expected benefits of registering;
- prices compared with registered businesses;
- a COVID-19 module in 7 surveys.

**A formal view of informality** also exists. Registered firms are asked whether they compete with informal firms (infor1), whether informal competitors are a major constraint (infor2), and whether they are the biggest obstacle (obst12). These sit in the Indicators Database and complement the informal surveys (Figure 6).

### 2.5 Countries and years

Informal surveys cover 21 economies. A formal survey within two years exists for 19 of the 22 informal surveys. It does not for Somalia 2019 (formal 2025), Sudan 2022 (formal 2014) and Yemen 2026 (formal 2013). Most formal surveys are stratified by region, and in 22 cases the formal region is the same city or its metropolitan area. Examples are Kabul, Dhaka, Phnom Penh, Bangui, Kinshasa, Baghdad, Jakarta, Lima, Dar es Salaam, Lusaka and Harare. This allows a like-for-like geography.

### 2.6 Which dashboard views work

**None works unchanged.** Every page computes national figures from formal indicator codes, and many depend on size classes, obstacle ratings or national macro data. The chart code, filters, maps and download buttons can be reused. The indicators, labels and geography cannot.

| Dashboard page | For informal data | What it needs |
|---|---|---|
| Overview (map, regional comparison, top obstacles) | Not applicable | A separate informal overview. Informal surveys have no obstacle questions and no national coverage. |
| Country Profile | With adjustments | Becomes a **city profile** (survey and city, or surveyed cities combined) with informal indicators and confidence intervals |
| Sector Profile, Cross-Sector | With adjustments | Use the three informal activity types, not the formal sectors |
| Size Profile, Cross-Size | Not applicable | Informal businesses sit below the smallest formal class. Bands of 1, 2, 3 to 4 and 5 or more people can be a filter inside informal pages. |
| Regional Profile, Cross-Regional | Not applicable | One to ten economies per region, measured in cities: regional averages would mislead |
| Cross-Country | With adjustments | Compare cities or surveys, always with the year and confidence intervals |
| Infrastructure | With adjustments | Its own indicators: needs electricity, on the grid, outage last month, water shortage last month, phone and computer use |
| Access to Finance | With adjustments | The largest overlap: account, loans, applications, reasons, day-to-day finance, mobile money |
| Corruption | With adjustments | One informal measure (bribes to stay in business), shown on its own |
| Workforce | With adjustments | People working including unpaid and family, women workers, reading, writing and computer skills, owner's gender |
| Performance | Not applicable | Replace with an informal "sales and profit" view (monthly, local currency, profit or loss, seasons) |
| Crime and Security | Not applicable | Not asked |
| Benchmark against national macro data | Not applicable | City surveys do not match national aggregates |
| Custom Analysis | With adjustments | Pick formal or informal as the dataset, never both in one chart |
| Data Quality, About | Extend | Weights, city coverage, effective sample sizes, the anomalies in Section 2.3 |

### 2.7 Side by side, or kept apart?

**Kept apart everywhere, except in one comparison view built for the purpose.** The statistical reasons:

1. **The populations are separate by definition.** Registered firms with five or more workers, and unregistered businesses of any size. A combined average has no population it describes. Its value would depend on sample sizes, which are set by budgets, not by the economy.
2. **The designs differ.** A list frame stratified nationally, against block sampling in named cities. Their weights estimate different totals (formal establishments in the country, informal businesses in a city), so they cannot be added into one "private sector" figure.
3. **The geography differs.** A national formal figure set beside an informal city figure compares Lusaka's informal businesses with Zambia's formal firms. Using the formal estimate for the same city or region, where the formal design supports it, removes most of this problem.
4. **The questions differ.** Even matched questions differ in recall period (last month against last fiscal year), base (all firms against grid-connected businesses) or scope (any loan against a bank loan). Only the questions marked comparable or close in Section 2.4 qualify.
5. **The timing differs.** Surveys can be years apart. We propose a limit of two years.
6. **Precision differs.** Informal city estimates are less precise. Showing both without confidence intervals would overstate the gaps.

So, for each matched question, the comparison view shows two clearly labelled series. One is informal businesses in a city (or surveyed cities combined). The other is registered firms in the same city or region (or nationally, marked as such), with small firms as a third series where useful. The view shows no total, no average across the two and no ranking that mixes them. Figure 2 shows the idea for bank accounts. In 20 of the 22 cities fewer than a third of informal businesses have one. Registered firms in the same cities mostly stand at 80% to 100%, with lower shares in Iraq's cities and Kinshasa. Lao PDR 2026 (81% informal) needs checking against the country questionnaire, since 2019 showed 5%. Appendix A lists all matched pairs.

![Figure 2. Bank accounts, informal and formal, in the same cities](informal-sector-review/fig2_city_bank.png)

Some matched questions tell a richer story than accounts. In most surveys about half the informal businesses that did not borrow say they had no need, which is close to the formal share. The next most common reasons are usually high interest rates or complex procedures (Figure 3). Up to 14% (Zimbabwe 2017) expect to be refused because they are not registered, a reason only the informal survey offers.

![Figure 3. Reasons informal businesses give for not applying for loans](informal-sector-review/fig3_loan_reasons.png)

## 3. The Indicators Database and the "not in this data" gaps

### 3.1 How it relates to what the dashboard computes

The dashboard already reads this database. Each row is a firm. Each indicator is already worked out for that firm: 0 or 100 for yes or no indicators, a number for the rest. Outliers have already been removed by the World Bank's rule. The published country value is the survey-weighted mean over the firms that answered, or the weighted median where the indicator is labelled as a median. Adding the missing indicators therefore uses the same source, the same firms, the same weights and the same method. Nothing incompatible is mixed in.

### 3.2 What it adds

| Gap in the dashboard | Indicator | Latest surveys with data | Statistic | Example: Kenya 2025 |
|---|---|---:|---|---|
| Losses due to outages | in4 (% of annual sales); in4_c (among firms with outages) | 181; 178 | in4 median; in4_c mean | 0.0% median (mean 2.7%); 3.6% among firms with outages |
| Firms not needing a loan | fin20 | 181 | Mean | 36.1% |
| Put off by loan terms | fin26 (complex procedures, rates, collateral) | 181 | Mean | 37.0% |
| Days to a loan decision | fin27 (surveys from 2023 onwards) | 157 | Mean | 18.8 days |
| Bribery depth | graft2 (% of public transactions with a bribe request) | 181 | Mean | 24.2% |
| Gifts by transaction | corr1 (tax meetings), corr6 (electricity connection), corr10 (operating licence), corr4 ("to get things done") | 178; 174; 176; 181 | Mean | 25.4%; 40.4%; 19.9%; 39.5% |
| Formal firms on informal competition | infor1, infor2, obst12 | 181 | Mean | 54.1%; 43.9%; 11.5% |

Still not available from this zip:
- **The separate reasons for not applying for a loan.** Only "no need" (fin20) and the grouped "terms" reason (fin26) are indicators. The old dashboard code read variables `fin19a` to `fin19e`, which do not exist. `fin19` is the share of working capital financed externally.
- **Internet access and email use.** Only own website (t5), internet disruptions (in21) and days to an internet connection (in22) exist.

Adding either would need the raw formal survey files, which the World Bank releases separately.

![Figure 6. Registered firms on informal competition](informal-sector-review/fig6_informal_competition.png)

### 3.3 Method rules, so nothing is mixed silently

1. **Medians where the World Bank publishes medians.**
   - These indicators are medians: in3 (outage duration), in4 (outage losses), in1 (days to an electricity connection), in5 (water connection), in22 (internet connection), bus3, tax1, tax4, tax5, tr18 and tr24.
   - The dashboard shows in3, in5 and in22 as weighted means under the World Bank's names.
   - For in3 the mean is higher than our weighted median in 170 of 181 latest surveys, and clearly different in about half (Figure 5).
   - Fix: compute weighted medians for these, or use the "if there were outages" averages (in3_c, in4_c) under their own labels.
2. **Do not merge different populations under one label.**
   - Older surveys measure water shortages for manufacturing firms only (in17, in6, in7). Surveys from 2023 onwards measure all firms (in18, in19, in20).
   - The dashboard fills one column from either, so a country's figure covers manufacturers in one year and all firms in another.
   - Keep them as separate indicators, or restrict both to manufacturing for trends. Capacity utilisation (t3) is also manufacturing-only and should say so.
3. **Newer indicators (marked B-READY) exist only for surveys from 2023 onwards.** Show them for the latest surveys and do not draw trends.
4. **Follow-up weights.** Use `wt_*_followups` for the six economies' follow-up variables.
5. **More than five observations,** as now.
6. **Rebuild everything from the new release, not only the new columns.** The release corrects in3 and replaces the latest survey of 47 economies.

![Figure 5. Mean and median outage duration](informal-sector-review/fig5_mean_median.png)

## 4. Recommended views

All informal pages sit under a new "Informal sector" menu, away from the formal pages. The comparison view sits there too.

1. **Informal overview.**
   - A map of the 78 cities, as points sized by the estimated number of businesses, and the coverage table.
   - Headline tiles: median people working, share one-person, run from home, woman-owned, bank account, mobile money.
   - A short note on what "informal" means here.
2. **City profile.**
   - Choose a survey and a city, or the surveyed cities combined.
   - Five panels: the owner, the business, money, infrastructure, registration.
   - Each figure carries its confidence interval and a flag when the effective sample is small.
3. **Informal benchmarks.** One indicator across cities and surveys, as bars with confidence intervals and the survey year. Filters: region, income group, activity type, owner's gender and business size band.
4. **Finance and mobile money.** Accounts, loans and applications, the reasons for not applying (Figure 3), sources of day-to-day finance, loan sources and guarantees, and the seven uses of mobile money.
5. **Why stay informal.** The reasons for not registering and the expected benefits of registering (asked in 13 surveys), prices against registered businesses, and bribes to stay in business.
6. **Formal and informal side by side.**
   - The matched questions only, following the rules in Section 2.7.
   - Same city or region first.
   - Shows "too far apart" when the surveys are more than two years apart.
   - Includes registered firms' view of informal competition (Figure 6), which the current data can show today.

On the existing formal pages, the gap indicators go where they belong:
- **Infrastructure:** losses due to outages, as a median with the average among firms with outages;
- **Access to Finance:** "no need" and "put off by terms" as a pair, and days to a decision for surveys from 2023 onwards;
- **Corruption:** bribery depth and gifts by type of transaction.

## 5. Data pipeline, privacy and effort

### 5.1 ETL changes

**Formal.**
- Switch the build to the November 2026 release.
- Extend the lean column list in `scripts/build_data.R` with in3_c, in4, in4_c, fin20, fin26, fin27, graft2, corr1 to corr10, infor1, infor2, infor4, infor5, obst12 and the follow-up weights.
- Add a small method table: indicator, statistic (mean or median), population (all firms or manufacturing), first year available, weight. Aggregation reads it, so medians and populations follow the World Bank everywhere.
- Split the merged water columns.
- Rebuild the committed aggregates and update the tests.

**Informal.**
- A separate build (`scripts/build_informal.R`, or Python on Modal) reads the raw file from the private Volume.
- It recodes answers: 1 yes, 2 no, negative codes missing.
- It derives about 45 indicators, with each definition written down.
- It sets the survey design: weights `wweak` (or `wmedian` where only that exists), strata = city by stratum, clusters = `id_cluster` or `id_square`.
- It writes city and survey estimates with standard errors, confidence intervals, respondent counts and effective sample sizes.

**Separate data.** Informal tables never join the formal country tables. They share only a lookup of country codes, regions and income groups.

### 5.2 Privacy and licensing

- **Raw files stay private.** The raw files and converted Parquet stay in the private Modal Volume `wbes-data`, built by the private Modal app `wbes-data-lab`. Neither has a web endpoint.
- **The informal pages need only aggregates.** No firm-level informal file goes into the dashboard image.
- **What is published.** Aggregates with at least 30 respondents and an effective sample of at least 30, flagged below 50, reusing the dashboard's existing suppression for small cells.
- **Licensing.** The World Bank releases Enterprise Surveys microdata to registered users under terms that do not allow passing the microdata on. Publishing our own aggregate estimates with a citation is the normal use. We should read the current terms once more before launch.
- **The public repository** receives code, documentation and aggregates only.

### 5.3 Effort

| Phase | Work | Working days |
|---|---|---:|
| 1. Formal upgrade | November 2026 release, gap indicators on existing pages, method table and medians, water split, registered firms' view of informality, tests, browser checks | 5 to 6 |
| 2. Informal pipeline and core views | Informal ETL with design-based errors and suppression; overview, city profile, finance and mobile money | 11 to 12 |
| 3. Remaining views | Informal benchmarks, why stay informal, side-by-side comparison, Data Quality and About pages, mobile view | 8 to 9 |
| Not counted | Waiting for the World Bank's answers on the data checks | |
| Total | | 24 to 27, about 5 to 6 weeks |

## 6. Decisions for Jean

| # | Question | Options | Recommendation |
|---|---|---|---|
| 1 | Where do informal pages live? | (a) A new "Informal sector" menu; (b) a formal or informal switch on existing pages; (c) a separate app | **(a)**: clean separation, formal pages untouched, one site |
| 2 | Which informal weight? | (a) `wweak`, with `wmedian` for Mozambique 2018 and Zimbabwe 2017; (b) let users choose; (c) `wmedian` everywhere | **(a)**: matches the World Bank since May 2025; the choice moves results little |
| 3 | What geography do informal figures name? | (a) The city, plus "surveyed cities combined" per survey; (b) the city only; (c) the country | **(a)**. Never (c): the surveys do not represent countries. |
| 4 | Formal and informal together? | (a) One dedicated comparison view with the rules in Section 2.7; (b) no comparison; (c) overlay informal on formal pages | **(a)** |
| 5 | Upgrade the formal data to the November 2026 release now? | (a) Yes, in phase 1, with a list of changed figures; (b) keep the December 2025 release | **(a)**: newer surveys for 47 economies, 8 new economies, corrected outage duration |
| 6 | Medians | (a) Follow the World Bank: medians where it uses them, labelled "median"; (b) keep means and relabel as averages | **(a)** |
| 7 | Data checks | (a) Use as published, flag in Data Quality, and ask the World Bank's Enterprise Analysis Unit about the Yemen and Sao Tome weights and the Lao PDR bank account jump; (b) hold those surveys back until answered | **(a)** |
| 8 | Small samples | (a) Hide below 30 respondents or effective sample 30, flag below 50; (b) show everything with intervals | **(a)** |
| 9 | Kenya has no informal survey | (a) Note it and wait for the World Bank; (b) look for another source (such as national small-business surveys) | **(a)** for now: other sources use different methods and would need their own review |

## Appendix A. Matched questions, informal against formal

Survey-weighted percentages. Informal figures are for the surveyed cities combined. Formal figures are national, for all firms and for small firms (5 to 19 workers), from the nearest formal survey. "Terms" is the share that did not apply because of complex procedures, interest rates or collateral. "n.a." means the question was not asked or fewer than 30 answered. Rows marked "too far apart" should not be shown side by side.

| Informal survey | Formal survey (years apart) | Bank account: informal / formal / formal small | Woman owner: informal / formal / formal small | No need for a loan: informal / formal / formal small | Did not apply: terms: informal / formal / formal small |
|---|---|---|---|---|---|
| Zimbabwe 2017 | 2016 (-1) | 11 / 92 / 93 | n.a. / 42 / 44 | 32 / 26 / 25 | 44 / 54 / 57 |
| Mozambique 2018 | 2018 (+0) | 10 / 84 / 81 | 51 / 28 / 28 | 48 / 46 / 44 | 20 / 43 / 46 |
| Lao PDR 2019 | 2018 (-1) | 5 / 55 / 49 | 73 / 36 / 45 | 78 / 50 / 54 | 4 / 25 / 19 |
| Somalia 2019 | 2025 (+6) (too far apart) | 23 / 71 / 70 | 60 / 15 / 16 | 44 / 27 / 24 | 29 / 69 / 72 |
| Zambia 2020 | 2019 (-1) | 13 / 96 / 94 | 57 / 41 / 37 | 49 / 36 / 35 | 34 / 50 / 50 |
| Iraq 2021 | 2022 (+1) | 10 / 44 / 38 | 7 / 4 / 3 | 31 / 28 / 24 | 46 / 53 / 56 |
| Bangladesh 2022 | 2022 (+0) | 17 / 88 / 82 | 10 / 7 / 5 | 57 / 53 / 54 | 16 / 16 / 16 |
| Ghana 2022 | 2023 (+1) | 30 / 91 / 90 | 66 / 35 / 34 | 53 / 51 / 50 | 27 / 34 / 36 |
| India 2022 | 2022 (+0) | 37 / 89 / 89 | 11 / 4 / 3 | 55 / 62 / 63 | 27 / 27 / 26 |
| Peru 2022 | 2023 (+1) | 15 / 100 / 100 | 68 / 55 / 58 | 39 / 37 / 39 | 37 / 13 / 10 |
| Sudan 2022 | 2014 (-8) (too far apart) | 28 / 98 / 99 | 22 / 8 / 4 | 52 / 59 / 61 | 26 / 22 / 19 |
| Central African Republic 2023 | 2023 (+0) | 5 / 91 / 88 | 57 / 57 / 63 | 59 / 6 / 2 | 23 / 67 / 64 |
| Indonesia 2023 | 2023 (+0) | 28 / 80 / 76 | 56 / 59 / 62 | 46 / 52 / 52 | 33 / 28 / 26 |
| Tanzania 2023 | 2023 (+0) | 11 / 80 / 78 | 52 / 13 / 13 | 42 / 44 / 45 | 33 / 35 / 33 |
| Cambodia 2024 | 2023 (-1) | 55 / 95 / 95 | 66 / 40 / 44 | 54 / 85 / 86 | 32 / 9 / 8 |
| Congo, Dem. Rep. 2024 | 2024 (+0) | 7 / 51 / 47 | 60 / 25 / 25 | 46 / 32 / 29 | 27 / 47 / 48 |
| Nepal 2024 | 2023 (-1) | 46 / 98 / 98 | 49 / 15 / 12 | 55 / 41 / 42 | 19 / 32 / 32 |
| Afghanistan 2025 | 2025 (+0) | 4 / 67 / 72 | 3 / 12 / 11 | n.a. / 52 / 50 | n.a. / 27 / 28 |
| Lao PDR 2026 | 2024 (-2) | 81 / 77 / 74 | 85 / 50 / 54 | n.a. / 58 / 59 | n.a. / 20 / 20 |
| Sao Tome and Principe 2026 | 2025 (-1) | 6 / 79 / 76 | 81 / 46 / 44 | n.a. / 34 / 32 | n.a. / 45 / 48 |
| Sri Lanka 2026 | 2025 (-1) | 31 / 65 / 63 | 38 / 18 / 14 | n.a. / 23 / 22 | n.a. / 49 / 48 |
| Yemen, Rep. 2026 | 2013 (-13) (too far apart) | 32 / 48 / 41 | 38 / 7 / 3 | n.a. / 48 / 44 | n.a. / 40 / 45 |

## Appendix B. How the figures were produced

- **Where.** On Modal, in the private app `wbes-data-lab` with the Volume `wbes-data`. The zip was downloaded from Google Drive into the Volume, checked (size, SHA-256, CRC of every zip member), unpacked, and each Stata file converted to compressed Parquet. Only aggregate summaries left Modal.
- **Informal estimates.**
  - Survey-weighted means over the businesses that answered, using `wweak` (`wmedian` for Mozambique 2018 and Zimbabwe 2017).
  - Answers coded 1 as yes and 2 as no; "don't know", refusals and "not applicable" set to missing.
  - Grid connection measured among businesses that need electricity; outages among those on the grid; water shortages among water users.
  - Standard errors by Taylor linearisation, with strata = city by stratum and clusters = `id_cluster` (or `id_square`).
  - Medians are weighted medians.
- **Formal estimates.** Weighted means of the firm-level indicators with `wt`. Small firms are `size` = 1. Weighted medians use the same weights. Regional averages are simple averages of each economy's latest survey.
- **What differs from World Bank publications.** Our informal estimates are computed from the raw database, so they can differ slightly from the World Bank's informal city profiles. Profiles published before May 2025 used `wmedian`, and the World Bank may apply small-sample rules we have not seen. Our weighted median for formal indicators may differ in rounding from the published one.
- **Code.** The analysis code is in `scripts/informal_review/`.
