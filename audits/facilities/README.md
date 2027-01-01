# How missing facility data affect the UP estimates

The main comparison asks how often women win open seats after a reservation,
comparing councils within the same block. It uses no Census controls.
All three full-sample results are identical when we rebuild the facility
indicators from the SHRUG 2.0 Stata file. The adjusted regressions admit
more councils and give slightly larger estimates.

| Elections | Archived sample | Stata sample | Archived estimate (pp) | Stata estimate (pp) | Archived p | Stata p |
|---|---:|---:|---:|---:|---:|---:|
| 2005–10 | 11,607 | 11,820 | 1.221 | 1.275 | .0719 | .0556 |
| 2010–15 | 9,904 | 10,057 | 1.702 | 1.833 | .0246 | .0149 |
| 2015–21 | 6,517 | 6,609 | 3.565 | 3.666 | .00023 | .00016 |

Estimates are in percentage points (pp). The [full comparison](comparison.csv)
also fits the unadjusted model on each sample with complete controls. For
2005–10 that estimate moves from 1.331 to 1.385 points. This helps separate
the change in who enters from the effect of including controls.

The Stata file supplies values where the archived panel has missing data.
No observed facility indicator is lost or reversed. For example, in 2005–10
the number of panel rows with medical, banking, power and road information
rises from 17,345 to 17,700. The adjusted model uses education in place of
roads and also requires an open seat, an observed winner, and other controls.
That is why the two sample increases differ.

This exercise holds the original reservation coding and geographic links
fixed. The exact Village Directory CSV archive in the manifest was unavailable.
The comparison cannot distinguish a source revision from earlier processing.
It provides no basis for overwriting the archived panel.

## Reproduction

Use the project's local Census crosswalk at
`data/shrug_gp_xwalk/data/shrug_LGD_matched.csv` and extract
`pc01_vd_clean_shrid.dta` from the SHRUG 2.0 Village Directory archive.
From the project root run
`Rscript --vanilla audits/facilities/check.R /path/to/pc01_vd_clean_shrid.dta`.
The script checks both input hashes, reuses the project's aggregation and
regression functions, reproduces the archived sample comparisons, and
checks all 18 rows. Append `--write` to regenerate the comparison.
