# Check the UP graduate gap against printed seat categories

The estimated difference in graduate winners between reserved and open UP seats in 2010 stays near −13.1 percentage points. The broad reading adds three observations.

| Measure | Original | Five checked | All linked |
|---|---:|---:|---:|
| Graduate winners in 2010 (pp) | -13.0896 | -13.0974 | -13.0964 |
| Elite quality pooled estimate (pp) | -4.5754 | -4.5758 | -4.5758 |

The 2010 estimate compares councils within districts. The combined estimate holds other settings fixed. All three runs use [the Delhi update in PR 12](https://github.com/in-rolls/quota_elite_quality/pull/12) at dc214bb. Compare across these columns to isolate UP changes. The update to Delhi is still under review.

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

The [shared replay](https://github.com/in-rolls/quota_spending_review/tree/2acfc526f05a3773f1fb4e3d8c758fdc008554aa/audits/up_returns) records the source versions, input requirements
and commands for rebuilding the estimates from the study snapshots.
