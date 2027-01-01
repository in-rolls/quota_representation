# The Limits of Electoral Gender Quotas in Rural Local Bodies

Varun Karekurve-Ramachandra and Gaurav Sood · [Paper and appendix (PDF)](ms/main.pdf)

When an Indian village council reserves its head position for a woman, does a woman stand a better chance of winning the next election once the seat is open? We follow four elections in more than 35,000 village councils in Rajasthan and Uttar Pradesh between 2005 and 2021. Women won about 13% of open seats when the preceding election had also been open. When the seat had been reserved for women in the preceding election, we estimate that a woman was one percentage point more likely to win (95% interval 0.4 to 1.7 points).

## Reproduce the paper

To compile the PDF from the saved [tables](tabs/) and [figures](figs/), run the following command from the repository root. It requires XeLaTeX, latexmk, and codespell.

```sh
bash ms/compile.sh
```

To reproduce the estimates, use R 4.6 and restore the packages recorded in `renv.lock`. The following commands start from the saved election panels and phone audit tables. The comparisons with other states and cities also use external data, including the two repositories listed below.

```sh
Rscript -e 'renv::restore()'
Rscript --vanilla scripts/run_all.R --from-panels
```

The [pipeline scripts](scripts/) are organized by stage and driven by [scripts/run_all.R](scripts/run_all.R): `01_data/` builds the election and survey panels, `02_main/` estimates the core short-term, long-term, pooling, and persistence effects, `03_mechanisms/` examines candidacy, recontesting, and allocation sensitivity, `04_extensions/` runs the supplementary state and city comparisons (with shared rural state logic in [scripts/lib/state_suite.R](scripts/lib/state_suite.R)), and `05_manuscript/` exports macros and typesets tables. The validation suite lives in [tests/testthat/](tests/testthat/). The [estimates and diagnostics](data/results/) are also available directly. To reproduce the 2020–2026 Rajasthan comparison with a sibling checkout of `in-rolls/local_elections` at [the pinned revision](https://github.com/in-rolls/local_elections/tree/9635e859e34c686b421dc3fdaa6c11c11efd0204), run `uv run scripts/04_extensions/09_rajasthan_2026.py` followed by `Rscript --vanilla scripts/04_extensions/10_rajasthan_2026_estimates.R`. The Python script verifies the input checksums and keeps name-based estimates separate from recorded outcomes.

## Urban comparisons and rural coverage

The [urban synthesis](scripts/04_extensions/08_urban_ward_synthesis.R) combines repeated elections within each setting before pooling settings. Its outputs include [ward-level comparisons by city and election](data/results/urban_ward_elections.csv) and [pooled estimates by office and outcome source](data/results/urban_ward_synthesis.csv). The [rural coverage audit](scripts/04_extensions/11_rural_coverage.R) lists [GP-head elections, published links, and outcome coverage](data/results/rural_coverage.csv). Reproduce the inventory with `Rscript --vanilla scripts/04_extensions/11_rural_coverage.R`.

The [Haryana analysis](scripts/04_extensions/01_supplementary_rural.R) uses three successive election pairs from 2000 to 2016. Each compares open GP-head seats within blocks using the probability, inferred from the winner’s name, that a woman won. In Haryana in 2022 women could contest only the seats reserved for them, so the audit's count of seats without a women's quota cannot be used as the number of seats open to both sexes. Haridwar's 2010 and 2015 elections contribute a separate district comparison based on 270 reviewed GP links. Maharashtra has recorded winner sex. Checking place names, election dates, and intervening returns leaves 1,821 open seats with measured outcomes in the 2017–2022 candidate pairs and 522 in 2018–2023. An intervening indirectly elected head could be absent from the direct-election returns. The [archived 2020 and 2022 amendments](https://github.com/in-rolls/local_elections_maharashtra/tree/3292f73/data/raw/legislation) document that change in selection. Odisha has state winner lists for 2017 and 2022. Using them requires final reservation orders for both elections, a GP crosswalk, and a measure of winner sex.

## Rebuild from source data

The main and supplementary analyses use the same [pooled election revision](https://github.com/in-rolls/local_elections/tree/9635e859e34c686b421dc3fdaa6c11c11efd0204). Rajasthan election panels and the 2026 comparison read the pooled tables directly. Uttar Pradesh panels and Bihar candidate records use state files at the revisions listed in the pooled release. The [Mumbai transition analysis](scripts/04_extensions/03_mumbai_transitions.R) reads the pooled ward transitions and the citywide 2017–2026 crosswalk and reports election win rates, reservation assignment checks, and comparisons within prior caste categories. It also averages the election differences with equal weights and computes both intervals by clustering on ward number. Its replication check reads Bhavnani’s original deposit from the Maharashtra archive at the revision recorded by the pool. The Bihar 2006 research roster and crosswalk, Delhi ward returns and crosswalks, and the urban UP chairperson returns enter through the national release. The phone audit, SHRUG covariates, and the local Rajasthan 2015 name-classification sensitivity have separate sources.

The [data manifest](data/manifest.yaml) identifies the election and geography files by version and checksum. The scripts look for them in the local cache (`~/data` by default) and in sibling repositories, and download pinned files as needed. Set `INDIA_DATA_HOME` to use a different cache. The [West Bengal analysis](data/west_bengal/) uses the sibling repositories `local_elections` and `quota_spending`.

For the full rebuild, obtain the licensed SHRUG village data from [Development Data Lab](https://www.devdatalab.org/shrug_download/). Request the SHRUG–LGD crosswalk and original phone audit workbooks from the authors and place them at these paths:

```text
data/shrug_gp_xwalk/data/shrug_LGD_matched.csv
data/raj/source/phone_survey_response/sampled_nos_full_analysis.xlsx
data/raj/source/phone_survey_response/sampled_mobile_nos_open_seats.xlsx
data/raj/source/phone_survey_response/jaipur_audit.xlsx
```

With those inputs in place, run the full analysis and compile the paper:

```sh
Rscript --vanilla scripts/run_all.R
bash ms/compile.sh
```

<!-- adjacent:start -->

## 🔗 Adjacent Repositories

- [in-rolls/quota_elite_quality](https://github.com/in-rolls/quota_elite_quality) — Effect of Gender Quotas on Some Qualities of Elites
- [in-rolls/quota_spending](https://github.com/in-rolls/quota_spending) — Effects of Randomly Assigned Reservations for Women Leaders in Indian Local Government on Allocation and Development Outcomes
- [in-rolls/local_elections_rajasthan](https://github.com/in-rolls/local_elections_rajasthan) — Rajasthan GP Election Reservation Status and Results for 2020--2022
- [in-rolls/local_elections_uttarakhand](https://github.com/in-rolls/local_elections_uttarakhand) — Data on Local Elections from Uttarakhand
- [in-rolls/local_elections_bihar](https://github.com/in-rolls/local_elections_bihar) — Bihar panchayat elections: 2016 candidates and votes for six offices; 2021 mukhiya candidates, results, winners and seat reservations

_Powered by [Adjacent](https://github.com/gojiplus/adjacent)_

<!-- adjacent:end -->

## Sensitivity to Uttar Pradesh reservation records

Using all linked seat categories adds a net 293 observations. The estimated increase in women winning open seats after a 2005 quota moves from 2.051 to 2.032 percentage points.

[Compare the original coding, five verified corrections and all linked returns](audits/up_returns/README.md).

The [archive comparison](audits/bootstrap/README.md) finds small changes in five UP bootstrap p-values even with the original coding. None crosses 5%.
