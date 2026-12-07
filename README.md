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
Rscript --vanilla scripts/99_run_all.R --from-panels
```

The [numbered scripts](scripts/) run in order. Steps 01 through 06 prepare the main election and survey data. Steps 07 through 37 estimate the electoral effects, examine potential explanations, and compare results across settings. Steps 38 and 39 prepare the numbers and tables for the manuscript. Steps 40 through 51 check the results. The [estimates and diagnostics](data/results/) are also available directly. A [separate runner](scripts/exploratory/99_run_exploratory.R) reproduces the supplementary state and city comparisons. To reproduce the 2020–2026 Rajasthan comparison with a sibling checkout of `in-rolls/local_elections` at [the pinned revision](https://github.com/in-rolls/local_elections/tree/74f4ba6f683e074f9f95febd7f2c5b6b0211d2b2), run `uv run scripts/exploratory/17_rajasthan_2026.py` followed by `Rscript --vanilla scripts/exploratory/18_rajasthan_2026_estimates.R`. The Python script verifies the input checksums and keeps name-based estimates separate from recorded outcomes.

## Urban comparisons and rural coverage

The [urban synthesis](scripts/exploratory/21_urban_ward_synthesis.R) combines repeated elections within each setting before pooling settings. Its outputs include [ward-level comparisons by city and election](data/results/urban_ward_elections.csv) and [pooled estimates by office and outcome source](data/results/urban_ward_synthesis.csv). The [rural coverage audit](scripts/exploratory/22_rural_coverage.py) lists [GP-head elections, published links, and outcome coverage](data/results/rural_coverage.csv). Reproduce the inventory with `uv run scripts/exploratory/22_rural_coverage.py`.

The clearest unused rural comparisons are Haryana's 2000–2005 and 2005–2010 elections. Both have a published GP crosswalk, prior reservation, and a winner-name probability. In Haryana in 2022 women could contest only the seats reserved for them, so the audit's count of seats without a women's quota cannot be used as the number of seats open to both sexes. Maharashtra has recorded winner sex and two sets of candidate GP links, 2017–2022 and 2018–2023. These exact-name pairs still need a state crosswalk and verification that the elections were consecutive. Haridwar's separate 2010 and 2015 elections have reservation and outcome data but need a reviewed crosswalk. Odisha has state winner lists for 2017 and 2022. Using them requires final reservation orders for both elections, a GP crosswalk, and a measure of winner sex.

## Rebuild from source data

The main and supplementary analyses use the same [pooled election revision](https://github.com/in-rolls/local_elections/tree/74f4ba6f683e074f9f95febd7f2c5b6b0211d2b2). Rajasthan election panels and the 2026 comparison read the pooled tables directly. Uttar Pradesh panels and Bihar candidate records use state files at the revisions listed in the pooled release. The [Mumbai transition analysis](scripts/exploratory/19_mumbai_transitions.R) reads the pooled ward transitions and the citywide 2017–2026 crosswalk and reports election win rates, reservation assignment checks, and comparisons within prior caste categories. It also averages the election differences with equal weights and computes both intervals by clustering on ward number. Its replication check reads Bhavnani’s original deposit from the Maharashtra archive at the revision recorded by the pool. The Bihar 2006 research roster and crosswalk, Delhi ward returns and crosswalks, and the urban UP chairperson returns enter through the national release. The phone audit, SHRUG covariates, and the local Rajasthan 2015 name-classification sensitivity have separate sources.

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
Rscript --vanilla scripts/99_run_all.R
bash ms/compile.sh
```

<!-- adjacent:start -->

<!-- adjacent:end -->
