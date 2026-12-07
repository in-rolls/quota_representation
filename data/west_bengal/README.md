# West Bengal

The Birbhum comparison relates reservation of the GP head position in 1998 to who held that office at the 2006 survey. Of 99 GPs open to women and men in 2003, 94 have an observed follow-up outcome. The five unresolved outcomes enter the bounds analysis. The survey records the incumbent at interview and does not identify the original election winner.

Run from the repository root:

```sh
Rscript --vanilla data/west_bengal/run.R
Rscript --vanilla data/west_bengal/tests/run_tests.R
```

The runner reads the sibling `local_elections` source archive and shared preparation code in `quota_spending/wb`. Set `WB_LOCAL_ELECTIONS` and `WB_QUOTA` to override those locations. The manifests pin the source files and shared code. The manuscript uses `data/selection_frame.csv` and the `tabs/selection_*.csv` estimates and bounds.
