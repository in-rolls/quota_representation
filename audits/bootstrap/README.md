# Do the archived bootstrap p-values reproduce?

All 108 coefficient estimates and standard errors match. The rerun changes
5 of 13 UP bootstrap p-values and none of the 14 Rajasthan values. Each
test appears twice in the export because the analysis reports two standard
errors for each estimate. The check counts each test once. No
comparison moves across 5%. The full UP history contrast `011-001` has the
largest change, from 0.38054 to 0.38464 with seed 120046.

Run `Rscript --vanilla audits/bootstrap/check.R` from the project root.
It pairs the [archive](../../data/results/model_inference.csv) with the
[rerun](../up_returns/results/base/model_inference.csv) by specification, checks the non-bootstrap estimates,
seeds and draw counts, then prints the disagreements.

The rerun is the original-coding arm of the [UP replay](https://github.com/in-rolls/quota_spending_review/tree/d3a9c9dfd7c354e6b2b666cccc6f5a575d68342f/audits/up_returns).
It rebuilt the UP panels before running `scripts/02_main/15_bootstrap_inference.R`
at 3f6f4b2. No printed corrections were applied. Recorded seeds do not
identify the mapping between random draws and clusters. The reason for
the differences remains open in [issue 16](https://github.com/in-rolls/quota_representation/issues/16).
