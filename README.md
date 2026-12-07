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

The [numbered scripts](scripts/) run in order. Steps 01 through 06 prepare the main election and survey data. Steps 07 through 37 estimate the electoral effects, examine potential explanations, and compare results across settings. Steps 38 and 39 prepare the numbers and tables for the manuscript. Steps 40 through 51 check the results. The [estimates and diagnostics](data/results/) are also available directly. A [separate runner](scripts/exploratory/99_run_exploratory.R) reproduces the supplementary state and city comparisons. To reproduce the 2020–2026 Rajasthan comparison with a sibling checkout of `in-rolls/local_elections` at [the pinned revision](https://github.com/in-rolls/local_elections/tree/01492c980d0a22cffab9aeb11ef2c4c049313aee), run `uv run scripts/exploratory/17_rajasthan_2026.py` followed by `Rscript --vanilla scripts/exploratory/18_rajasthan_2026_estimates.R`. The Python script verifies the input checksums and keeps name-based estimates separate from recorded outcomes.

## Rebuild from source data

The main and supplementary analyses use the same [pooled election revision](https://github.com/in-rolls/local_elections/tree/01492c980d0a22cffab9aeb11ef2c4c049313aee). Rajasthan election panels and the 2026 comparison read the pooled tables directly. Uttar Pradesh panels, Bihar candidate records and the Bihar 2006 research roster use state files at the revisions listed in the pooled release. The [Mumbai transition analysis](scripts/exploratory/19_mumbai_transitions.R) reads the pooled ward transitions and the citywide 2017–2026 crosswalk and reports election win rates, reservation assignment checks, and comparisons within prior caste categories. It also averages the election differences with equal weights and computes both intervals by clustering on ward number. Its replication check reads Bhavnani’s original deposit from the Maharashtra archive at the revision recorded by the pool. The Delhi ward crosswalk has its own state release pin. The phone audit, SHRUG covariates, and the local Rajasthan 2015 name-classification sensitivity have separate sources.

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
