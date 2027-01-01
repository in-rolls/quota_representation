# Women winning open seats in 2010

The estimated increase in women winning an open 2010 seat after a 2005 reservation moves from 2.051 to 2.032 percentage points. The broad run adds 293 observations to that regression.

| Measure | Original | Five checked | All linked |
|---|---:|---:|---:|
| Women winning in 2010 after 2005 quota (pp) | 2.0507 | 2.0600 | 2.0320 |
| Open seat sample | 28,002 | 28,003 | 28,295 |
| Pooled representation estimate (pp) | 1.0160 | 1.0175 | 1.0131 |

The estimate compares councils in the same block. The linked sample grows from 41,890 to 42,335. The regression sample grows from 28,002 to 28,295. Both changes are net counts. The check recomputes the equal-weight estimate from six state and election comparisons. Baseline estimates and standard errors match the archive. Some bootstrap p-values differ by up to 0.0041. Neither alternative moves any of the 27 distinct bootstrap tests across 5%. Each test appears twice in the export, once per standard-error method.

The [UP source audit](https://github.com/in-rolls/local_elections_up/pull/19)
reads the seat column separately from the winner. The five checked changes
are statewide. The broad scenario uses all 98,150 linked rows, changing
119 known flags and filling 745 missing ones. The other rows retain their
original coding. The broad run tests sensitivity because 114 disagreements
still need visual review. Percentages marked pp are percentage points.

## Reproduce the comparison

Run `Rscript --vanilla audits/up_returns/check.R` at the repository root.
It checks the [comparison](comparison.csv) against the aggregate tables
for the [original](results/base), [five checked](results/five) and
[broader](results/all) runs using base R.

The [shared replay](https://github.com/in-rolls/quota_spending_review/tree/d3a9c9dfd7c354e6b2b666cccc6f5a575d68342f/audits/up_returns) records the source versions, input requirements
and commands for rebuilding the estimates from the study snapshots.
