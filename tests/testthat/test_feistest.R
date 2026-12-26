#################################
#### feistest and bsfeistest ####
#################################
context("Unit tests feistest and bsfeistest")


data("mwp", package = "feisr")

### Estimate model (subset of obs)

wages.feis <- feis(lnw ~ marry + enrol + yeduc
                   | exp, data = mwp[mwp$id <= 50, ], id = "id")


### Estimate art and bsht

art0 <- feistest(wages.feis, robust = TRUE)

art <- feistest(wages.feis, robust = TRUE, terms = c("marry", "enrol"))

bsht0 <- bsfeistest(wages.feis, rep = 10, seed = 133213, prog = FALSE)

bsht <- bsfeistest(wages.feis, rep = 10, seed = 133213, prog = FALSE, terms = c("marry", "enrol"))




### Check terms
test_that("Terms in feistest", {
  expect_equal(length(art0$wald_feis$Terms), 3, tolerance = 1e-10)
  expect_equal(length(art0$wald_fe$Terms), 4, tolerance = 1e-10)
  expect_equal(length(art$wald_feis$Terms), 2, tolerance = 1e-10)
  expect_equal(length(art$wald_fe$Terms), 3, tolerance = 1e-10)
})

test_that("Terms in bsfeistest", {
  expect_equal(length(bsht0$wald_feis$Terms), 3, tolerance = 1e-10)
  expect_equal(length(bsht0$wald_fe$Terms), 4, tolerance = 1e-10)
  expect_equal(length(bsht$wald_feis$Terms), 2, tolerance = 1e-10)
  expect_equal(length(bsht$wald_fe$Terms), 3, tolerance = 1e-10)
})



### Unit tests of feistest
art0_1 <- 0.93
art1_1 <- 0.89

art0_2 <- 14.34
art1_2 <- 8.70

art0_3 <- 1.54
art1_3 <- 1.05

test_that("Unit test for feistest", {
  expect_equal(art0$wald_feis$result$chi2[1], art0_1, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(art0$wald_fe$result$chi2[1], art0_2, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(art0$wald_re$result$chi2[1], art0_3, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(art$wald_feis$result$chi2[1], art1_1, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(art$wald_fe$result$chi2[1], art1_2, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(art$wald_re$result$chi2[1], art1_3, tolerance = 2e-2, check.attributes = FALSE)
})


### Unit tests of bsfeistest
bsht0_1 <- 1.03
bsht1_1 <- 0.99

bsht0_2 <- 5.01
bsht1_2 <- 4.05

bsht0_3 <- 1.69
bsht1_3 <- 0.94

test_that("Unit test for feistest", {
  expect_equal(bsht0$wald_feis$result$chi2[1], bsht0_1, tolerance = 2e-1, check.attributes = FALSE)
  expect_equal(bsht0$wald_fe$result$chi2[1], bsht0_2, tolerance = 2e-1, check.attributes = FALSE)
  expect_equal(bsht0$wald_re$result$chi2[1], bsht0_3, tolerance = 2e-1, check.attributes = FALSE)
  expect_equal(bsht$wald_feis$result$chi2[1], bsht1_1, tolerance = 5e-1, check.attributes = FALSE)
  expect_equal(bsht$wald_fe$result$chi2[1], bsht1_2, tolerance = 5e-1, check.attributes = FALSE)
  expect_equal(bsht$wald_re$result$chi2[1], bsht1_3, tolerance = 5e-1, check.attributes = FALSE)
})


### pvalue tests of feistest bsfeistest
test_that("P value for feistest and bsfeistest", {
  expect_equal(art$wald_feis$result$chi2[3], 0.64, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(art0$wald_feis$result$chi2[3], 0.82, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(bsht$wald_feis$result$chi2[3], 0.61, tolerance = 2e-2, check.attributes = FALSE)
  expect_equal(bsht0$wald_re$result$chi2[3], 0.64, tolerance = 1e-1, check.attributes = FALSE)
})

### tol forwarding in feistest and bsfeistest
test_that("feistest forwards tol to cluster-robust vcov solve", {
  mwp_sub <- mwp[mwp$id <= 50, ]
  set.seed(1)
  mwp_sub$exp_big <- mwp_sub$exp * 1e4
  mwp_sub$lnw_u <- mwp_sub$lnw + ave(mwp_sub$id, mwp_sub$id,
                                     FUN = function(x) rnorm(1, 0, 100))

  mod_default <- feis(lnw_u ~ marry + enrol + yeduc | exp_big,
                      data = mwp_sub, id = "id")
  expect_error(feistest(mod_default, robust = TRUE),
               "system is computationally singular")

  mod_tol <- feis(lnw_u ~ marry + enrol + yeduc | exp_big,
                  data = mwp_sub, id = "id", tol = 1e-30)
  ht_model_tol <- feistest(mod_tol, robust = TRUE)
  ht_arg_tol <- feistest(mod_default, robust = TRUE, tol = 1e-30)

  expect_s3_class(ht_model_tol, "feistest")
  expect_s3_class(ht_arg_tol, "feistest")
  expect_equal(ht_model_tol$vcov1, ht_arg_tol$vcov1, tolerance = 1e-12)
  expect_equal(art0$vcov1, plm::vcovHC(art0$CREIS, type = "sss"), tolerance = 1e-12)
})

test_that("bsfeistest forwards tol to feis estimation", {
  mwp_sub <- mwp[mwp$id <= 50, ]
  set.seed(1)
  mwp_sub$exp2 <- mwp_sub$exp + rnorm(nrow(mwp_sub), 0, 1e-6)

  mod_tol <- feis(lnw ~ marry + enrol + yeduc | exp + exp2,
                  data = mwp_sub, id = "id", tol = 1e-30)
  bs_model_tol <- bsfeistest(mod_tol, type = "bs1", rep = 5, seed = 1, prog = FALSE)
  expect_s3_class(bs_model_tol, "bsfeistest")

  expect_error(
    bsfeistest(mod_tol, type = "bs1", rep = 5, seed = 1, prog = FALSE, tol = 1e-4),
    "Perfect collinearity in slope variables"
  )
})

