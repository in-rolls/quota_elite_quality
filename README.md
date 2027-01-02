# Female reservation and the qualifications of local elected officials

How does reserving an office for women change the qualifications of the person elected? We analyze **rural panchayats and urban councils separately**, by state, election and office.

**[Read the manuscript](manuscript/main.pdf)** · [Editable source](manuscript/main.Rmd) · [Evidence guide](evidence/) · [Original paper excerpts](evidence/excerpts/) · [Source links and table locations](evidence/sources.csv) · [Input hashes](evidence/analysis_inputs.csv)

## Rural panchayats

Bihar and UP show lower graduate shares among elected village heads. Rajasthan has a negative estimate among classified winners, but extensive missing education prevents an all-winner conclusion. Kerala's ward-member estimates are much closer to zero. The regressions control for caste reservation and district or block; a causal interpretation requires conditional comparability of reserved and open seats. Unclassified education stays missing. [Estimates, intervals and sample sizes](manuscript/main.pdf).

![Rural village heads: graduate-share differences and 95% confidence intervals](figs/rural_heads.png)

[Missing-education bounds](manuscript/main.pdf) · [Kerala by election and office](figs/kerala_education.png) · [Bihar's six offices](figs/bihar_2016_education.png)

## Urban councils

Mumbai's reserved-seat councillors have fewer pending criminal cases and a higher estimated graduate share, although the education interval includes zero. Cases are allegations, not convictions. [Estimates and intervals](manuscript/main.pdf).

[Mumbai figure](figs/mumbai_quality.png)

Delhi adds the 2012, 2017 and 2022 elections. Graduate-share intervals include zero in each; reserved-seat winners have fewer recorded pending cases in all three. The regressions control for assembly constituency and caste reservation, with clustering by assembly constituency. [Estimates, coverage, and missing-record bounds](manuscript/main.pdf).

![Urban Delhi: graduate share and pending criminal cases by election](figs/delhi_quality.png)

Delhi qualifications now come from individual MyNeta profiles, after source checks exposed conflicting education entries in the older files. Winner rosters and geography come from [Goyal’s deposit](https://doi.org/10.7910/DVN/9XPV4I), [2022 results](https://data.opencity.in/dataset/delhi-mcd-elections-2022) and the [SEC gazette](https://sec.delhi.gov.in/sites/default/files/SEC/generic_multiple_files/reservationorder_0.pdf). The [2012 SEC notification, p. 7](https://sec.delhi.gov.in/sites/default/files/SEC/universal-tab/district_election_officers-2012.pdf#page=7) places ward 212 (New Ashok Nagar) in assembly constituency 55 (Trilokpuri). This restores four wards in each of 68 constituencies. Missing profiles stay missing. The pending case measure excludes conviction tables. [Upstream data and parser](https://github.com/in-rolls/local_elections/tree/3ce4c6df28320dd66687054af7c4495801c02f83/data/delhi). [Source comparison code](R/urban.R) · [SEC source excerpt](evidence/excerpts/delhi_2022_reservation_annexure_b.png) · [ADR education table](evidence/excerpts/delhi_2022_adr_education.png).

The manuscript reviews evidence on officials' qualifications, candidate selection as a possible mechanism, and the relationship between qualifications and governing performance. The [literature guide](evidence/literature/) records the comparison with the spending project's papers, source-version problems, and the closest articles used to guide the paper's organization. Graduate share is the common education outcome; the appendix also reports illiteracy. Each extracted comparison identifies its source version and table.

## Occupation, assets and the literature

Reserved-seat winners are far more likely to report no occupation, unemployment, homemaking or study in Rajasthan, Kerala and Delhi, including settings with small estimated education differences, and declare fewer assets in Rajasthan and Uttar Pradesh. [Estimates](manuscript/main.pdf) · [occupation coding](R/analysis.R).

The schooling meta-analysis combines eligible literature comparisons with this paper's estimates on an approximate SD scale, with repeated elections nested within settings. Our Bihar estimate enters once; Bamezai's citizen-standardized local RD estimate remains separate. Results and the abstract emphasize the contrast between village-head deficits and the smaller gaps in Kerala, Mumbai and Delhi. The forest plot shows separate group summaries; the overall average remains in the appendix. [Forest plots](figs/) · [study files](evidence/literature/studies/).

[Deposit audit](evidence/deposit_audit.md): the Delhi 2012 education in Karekurve-Ramachandra and Lee's AJPS deposit agrees with winners' MyNeta profiles at close to the rate obtained by shuffling graduate labels; their Mumbai deposit agrees.

## Reproduce

R packages are pinned in `renv.lock`. The paper also requires Pandoc and XeLaTeX.

```sh
make restore
make check
```

`make check` runs lint, verifies upstream input hashes, computes the analyses in memory, runs regression checks, and builds the figures and manuscript. `make paper` rebuilds the paper; `make test` recomputes the analysis and runs the tests. `make format` formats R code.

The [tests](tests/) check missing-value coding, unique winner samples, reservation labels, explicit OLS against the fitted coefficients, manually calculated clustered standard errors, missing-outcome bounds, and literature pooling without duplicate samples. They also check office labels and manuscript summaries. Assertions about effect signs flag prose that needs review when results change; they do not validate causal assumptions.

The build starts in [build.R](build.R). The analysis code has five parts:

- [R/analysis.R](R/analysis.R): input verification, shared occupation coding, and the analysis runner.
- [R/rural.R](R/rural.R): Bihar, Uttar Pradesh, Rajasthan, and Kerala preparation, estimates, and missing-education bounds.
- [R/urban.R](R/urban.R): Mumbai and Delhi preparation, estimates, and source comparisons.
- [R/literature.R](R/literature.R): study extraction and meta-analysis.
- [R/paper.R](R/paper.R): manuscript values, formatted tables, and figures.

The default inputs are in the sibling `../local_elections` checkout ([in-rolls/local_elections](https://github.com/in-rolls/local_elections)). Set `LOCAL_ELECTIONS_MASTER` to use a different verified master directory. Exact hashes and state source revisions are recorded in [the input manifest](evidence/analysis_inputs.csv). State repositories own collection, parsing and cross-year linkage; the central repository standardizes election events; this repository estimates reservation effects.

Original source downloads, including replication deposits, may be retained in `data/` with their URLs, versions, and checksums recorded. For the manifest files other than the [Delhi winners table](https://github.com/in-rolls/local_elections/blob/3ce4c6df28320dd66687054af7c4495801c02f83/data/delhi/release/winners.parquet) and for `data/sources.json` (used to verify state revisions), use [this upstream snapshot](https://github.com/in-rolls/local_elections/tree/1ba3a96a34afc485b279220b57d1a6ea415928ff). The Mumbai deposit comparison also requires network access to the [2012 MyNeta winners table](https://www.myneta.info/bmc2012/index.php?action=show_winners&sort=default). The build checks the parsed table against its recorded hash.

Preparation, estimation, missing-data bounds, plots, tests, and manuscript tables share R objects in one build process. Tables use `knitr::kable()` directly; the literature appendix has a formatted LaTeX include in [tabs](tabs/). The build saves [figures](figs/) and [the manuscript](manuscript/main.pdf). It does not save prepared datasets, result CSVs, or session logs.

To inspect results without writing files:

```r
source("R/analysis.R")
report <- run_analysis()
knitr::kable(report$rural)
```

The deposit comparison reads the replication data from the upstream checkout and the Mumbai 2012 winners page from MyNeta. The parsed MyNeta table is checked against its recorded hash; it is not saved locally. An internet connection is required for that source check. [Source comparison](evidence/deposit_audit.md).

[Data inventory](evidence/data_inventory.csv) records coverage and analyses not undertaken. The [adapter diff](evidence/central_adapters.patch) documents the earlier UP integration. Superseded descriptive analyses remain in Git history.

There is no hosted CI because the inputs live outside this repository. Local checks require the upstream inputs; missing or changed inputs fail explicitly. Bihar 2021 affidavit extraction remains stopped.

<!-- adjacent:start -->

## 🔗 Adjacent Repositories

- [in-rolls/quota_assignment](https://github.com/in-rolls/quota_assignment) — Geographic variation in women's and caste reservation assignment across Indian local governments
- [in-rolls/quota_governance](https://github.com/in-rolls/quota_governance) — Women's political reservations and local governance in India
- [in-rolls/quota_representation](https://github.com/in-rolls/quota_representation) — The Effect of Gender Quotas in Local Bodies on Women's Representation in Rural India
- [in-rolls/quota_corruption](https://github.com/in-rolls/quota_corruption) — Women’s seat reservations and corruption in rural India: published bribery evidence and SEPRI survey analysis.
- [in-rolls/quota_spending](https://github.com/in-rolls/quota_spending) — Effects of Randomly Assigned Reservations for Women Leaders in Indian Local Government on Allocation and Development Outcomes

_Powered by [Adjacent](https://github.com/gojiplus/adjacent)_

<!-- adjacent:end -->

## Sensitivity to Uttar Pradesh reservation records

In 2010, winners in reserved seats were about 13.1 percentage points less likely to be graduates than winners in open seats in the same district. All three readings give nearly the same estimate.

[Compare the original coding, five verified corrections and all linked returns](audits/up_returns/README.md).
