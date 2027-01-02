testthat::test_that("office names use factor values rather than their internal codes", {
  tiers <- factor(c("block_member", "gp_ward", "zp_member"), levels = c("zp_member", "gp_ward", "block_member"))
  testthat::expect_identical(office_name(tiers), c("Block member", "Ward member", "District member"))
  testthat::expect_identical(office_name(as.character(tiers)), office_name(tiers))
})

testthat::test_that("the abstract's setting summary matches the computed estimates", {
  ss <- setting_summary()
  head_rows <- rural$tier == "gp_head" & rural$outcome == "graduate_plus" & rural$state %in% c("Bihar", "Uttar Pradesh")
  heads <- rural[head_rows, ]
  testthat::expect_equal(ss$head_gap, 100 * c(-max(heads$estimate), -min(heads$estimate)))
  testthat::expect_true(all(heads$conf_high < 0))
  kerala <- rural[rural$state == "Kerala" & rural$tier == "gp_ward" & rural$outcome == "graduate_plus", ]
  testthat::expect_true(all(kerala$conf_low < 0 & kerala$conf_high > 0))
  testthat::expect_true(all(delhi$conf_high[delhi$outcome == "any_criminal"] < 0))
})

testthat::test_that("reserved-seat winners are younger on average in every setting", {
  testthat::expect_true(all(rural$estimate[rural$outcome == "age"] < 0))
  testthat::expect_true(all(delhi$estimate[delhi$outcome == "age"] < 0))
  testthat::expect_lt(mumbai$coef_quota[mumbai$outcome == "councillor_age"], 0)
})

testthat::test_that("the inventory parses and both Delhi audit inputs are pinned", {
  fields <- utils::count.fields("evidence/data_inventory.csv", sep = ",", quote = '"')
  testthat::expect_true(all(fields == 8L))
  inputs <- readr::read_csv("evidence/analysis_inputs.csv", show_col_types = FALSE)
  testthat::expect_true(all(c("varun_datasetfull.tab", "winners_2012.json.gz") %in% basename(inputs$path)))
})
