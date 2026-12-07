# Electoral gender quotas in rural India

Research code and manuscript for *The Limits of Electoral Gender Quotas in Rural Local Bodies*, by Varun Karekurve-Ramachandra and Gaurav Sood. The analysis follows local elections in Rajasthan (2005–2020) and Uttar Pradesh (2005–2021).

[Read the manuscript (PDF)](ms/main.pdf).

## Reproduce

Run the following from the repository root with R 4.6, XeLaTeX, latexmk, and codespell installed:

```sh
Rscript -e 'renv::restore()'
Rscript --vanilla scripts/99_run_all.R
bash ms/compile.sh
```

To start with the committed election panels and reviewed phone records, run `Rscript --vanilla scripts/99_run_all.R --from-panels`. To build only the paper from the saved exhibits, run `bash ms/compile.sh`.

## Pipeline

The numbers in [scripts/](scripts/) give the execution order.

| Steps | Work |
|---|---|
| 01–06 | Prepare Rajasthan and UP election panels, link Census data, and reconstruct the phone audit |
| 07–27 | Describe the samples, estimate and pool electoral effects, and analyze candidacy and officeholder characteristics |
| 28–37 | Compare additional settings, trace reservation histories, link returning candidates, and check sensitivity |
| 38–39 | Generate manuscript numbers and format tables |
| 40–51 | Validate samples, estimates, uncertainty, and exhibits |

[Manuscript tables](tabs/) and [figures](figs/) feed the LaTeX build. [Analysis outputs](data/results/) include model estimates, diagnostics, and supplementary tables. The additional-settings analysis reads the [West Bengal study](data/west_bengal/). The separate [exploratory runner](scripts/exploratory/99_run_exploratory.R) reproduces the other state and city analyses. Shared R functions live in `scripts/lib/`; standalone audits, the original survey sampler, and the Bihar transliteration utility live in `scripts/supplemental/`.

## Data access

[data/manifest.yaml](data/manifest.yaml) pins the upstream election and geography files. The resolver checks the versioned cache (default `~/data`), sibling checkouts, and pinned remote sources. Set `INDIA_DATA_HOME` to change the cache location. Obtain licensed SHRUG inputs from [Development Data Lab](https://www.devdatalab.org/shrug_download/). The West Bengal build also uses the sibling `local_elections` and `quota_spending` repositories.

In addition to the pinned election sources and licensed SHRUG inputs below,
the source rebuild requires these author-held
files at their original paths:

- `data/shrug_gp_xwalk/data/shrug_LGD_matched.csv`
- `data/raj/source/phone_survey_response/sampled_nos_full_analysis.xlsx`
- `data/raj/source/phone_survey_response/sampled_mobile_nos_open_seats.xlsx`
- `data/raj/source/phone_survey_response/jaipur_audit.xlsx`

These files are excluded from Git. Obtain the geography files from the authors
and arrange access to the original interview workbooks before running the full
source rebuild. A public checkout can reproduce the electoral results from the
committed panels; it cannot independently rebuild the survey tables or those
geographic crosswalks.

<!-- adjacent:start -->

<!-- adjacent:end -->
