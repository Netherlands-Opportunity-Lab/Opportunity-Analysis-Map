# Kansenkaart CBS output rules (src/lib/suppression_functions.R), decisions of
# 14-12-2026: rules 2/3 for means only, a regression gets code 8 when its mean
# fails 2 or 3. Toy tables, no CBS data.
root <- file.path("..", "..")
source(file.path(root, "src", "lib", "suppression_functions.R"))

# one outcome x area x subgroup: the mean ('all') and three regressions
cell <- function(est_all, est_reg = c(.3, .3, .3), n = 200, binary = TRUE, region_id = "1011") {
  data.frame(outcome = "c35_employed", binary = binary,
             income_group = c("all", "Low", "Mid", "High"), gender_group = "all",
             region_type = "postcode4", region_id = region_id,
             n = n, est = c(est_all, est_reg), lwr = 0, upr = 1, stringsAsFactors = FALSE)
}

test_that("rules 2 and 3 do not apply to a regression", {
  g <- cell(est_all = .5, est_reg = c(.02, .5, .98))   # .02 * 200 = 4, (1 - .98) * 200 = 4
  r <- kaart_reasons(g, regression = g$income_group != "all")
  expect_true(all(is.na(r)))
})

test_that("rules 2 and 3 still apply to a mean", {
  g <- cell(est_all = .03)
  r <- kaart_reasons(g, regression = g$income_group != "all")
  expect_equal(r[1], "2. est*n < 10")
  expect_true(all(is.na(r[-1])))
})

test_that("a regression gets code 8 when its mean fails 2 or 3", {
  g <- rbind(cell(est_all = .03), cell(est_all = .97, region_id = "1012"), cell(est_all = .5, region_id = "1013"))
  out <- kaart_suppress(g, regression = g$income_group != "all", group_col = "income_group")
  expect_equal(out$reason_of_na[1:4], c("2. est*n < 10", rep(REASON_COMPLEMENTARY, 3)))
  expect_equal(out$reason_of_na[5:8], c("3. (1-est)*n < 10", rep(REASON_COMPLEMENTARY, 3)))
  expect_true(all(is.na(out$reason_of_na[9:12])))
  expect_true(all(is.na(out$est[1:8])) && all(!is.na(out$est[9:12])))
})

test_that("the link only follows rules 2 and 3, and only within the same cell", {
  g <- cell(est_all = 5, est_reg = c(5, 5, 5), n = 11, binary = FALSE)   # all: n 11 passes; regressions: n < 12
  out <- kaart_suppress(g, regression = g$income_group != "all", group_col = "income_group")
  expect_true(is.na(out$reason_of_na[1]))
  expect_equal(out$reason_of_na[2:4], rep("1. fewer than 12 obs", 3))   # own reason, no code 8 added
})

test_that("without group_col there is no link (as before)", {
  g <- cell(est_all = .03)
  out <- kaart_suppress(g, regression = g$income_group != "all")
  expect_true(all(is.na(out$reason_of_na[2:4])))
})

test_that("continuous outcomes: no rules 2/3, code 4 for est == 0, no link", {
  g <- cell(est_all = 0, est_reg = c(0, 5, 10), binary = FALSE)
  out <- kaart_suppress(g, regression = g$income_group != "all", group_col = "income_group")
  expect_equal(out$reason_of_na, c("4. est == 0", "4. est == 0", NA, NA))
})
