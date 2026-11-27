mc_hd <- customHD(~ a * D^b / (k + D^b),
  parameters = c(a = 57.1, b = 0.73, k = 21.79), sigma = 0.181, link = "log")

test_that("customHD checks its arguments", {
  expect_s3_class(mc_hd, "customHD")
  expect_error(customHD(H ~ a * D, c(a = 1), sigma = 0.1), "one-sided")
  expect_error(customHD(~ a * D, c(1), sigma = 0.1), "named")
  expect_error(customHD(~ a * D^b, c(a = 1), sigma = 0.1), "names of `parameters`")
  expect_error(customHD(~ a, c(a = 1), sigma = 0.1), "diameter")
  expect_error(customHD(~ a * D, c(a = 1), sigma = -1), "sigma")
})

test_that("retrieveH and predictHeight give the mean height of a customHD model", {
  D <- c(10, 50, 100)
  H_median <- 57.1 * D^0.73 / (21.79 + D^0.73)
  H_mean <- H_median * exp(0.181^2 / 2)
  expect_equal(retrieveH(D, model = mc_hd)$H, H_mean)
  expect_equal(retrieveH(D, model = mc_hd)$RSE, 0.181)
  expect_equal(as.vector(predictHeight(as.matrix(D), mc_hd)), H_mean)

  # Identity link: no correction
  id_hd <- customHD(~ a + b * D, c(a = 2, b = 0.5), sigma = 1, link = "identity")
  expect_equal(retrieveH(D, model = id_hd)$H, 2 + 0.5 * D)
})

test_that("predictHeight with error draws log-normal heights around the median", {
  set.seed(1)
  D <- matrix(50, nrow = 2, ncol = 20000)
  H <- predictHeight(D, mc_hd, err = TRUE)
  H_median <- 57.1 * 50^0.73 / (21.79 + 50^0.73)
  expect_equal(dim(H), dim(D))
  expect_equal(median(H), H_median, tolerance = 0.01)
  expect_equal(sd(log(H)), 0.181, tolerance = 0.02)
})

test_that("customHD takes several sets of parameter values", {
  sets <- data.frame(a = c(50, 57.1, 64), b = c(0.7, 0.73, 0.76), k = 21.79)
  mod <- customHD(~ a * D^b / (k + D^b), sets, sigma = c(0.15, 0.181, 0.21))
  expect_equal(mod$parameters, colMeans(sets))
  expect_equal(mod$sigma, mean(c(0.15, 0.181, 0.21)))
  expect_equal(nrow(mod$param_sets), 3)
  expect_output(print(mod), "3 sets")
  expect_error(customHD(~ a * D, data.frame(a = 1:2), sigma = c(0.1, 0.2, 0.3)), "sigma")
  expect_error(customHD(~ a * D^b, data.frame(a = 1:2), sigma = 0.1), "names of `parameters`")

  # Without error: the mean over the sets of the mean height
  D <- c(10, 50, 100)
  H_sets <- sapply(1:3, function(i) {
    sets$a[i] * D^sets$b[i] / (sets$k[i] + D^sets$b[i]) * exp(mod$param_sets$sigma[i]^2 / 2)
  })
  expect_equal(retrieveH(D, model = mod)$H, rowMeans(H_sets))

  # With error: iteration j uses set j for all trees
  set.seed(1)
  mod0 <- customHD(~ a * D^b / (k + D^b), sets, sigma = 0)
  H <- predictHeight(matrix(D, nrow = 3, ncol = 3), mod0, err = TRUE)
  expect_equal(H, sapply(1:3, function(i) sets$a[i] * D^sets$b[i] / (sets$k[i] + D^sets$b[i])))
  # Fewer sets than iterations: the sets first, then resampled
  H <- predictHeight(matrix(50, nrow = 1, ncol = 200), mod0, err = TRUE)
  H_set <- sets$a * 50^sets$b / (sets$k + 50^sets$b)
  expect_equal(as.vector(H[1, 1:3]), H_set)
  expect_true(all(round(H, 8) %in% round(H_set, 8)))
  expect_equal(length(unique(round(as.vector(H), 8))), 3)

  # One set, as a data frame: the same as a named vector
  one <- customHD(~ a * D^b / (k + D^b), sets[2, ], sigma = 0.181)
  expect_equal(retrieveH(D, model = one)$H, retrieveH(D, model = mc_hd)$H)
})

test_that("parameter uncertainty of a customHD model is propagated by AGBmonteCarlo", {
  set.seed(3)
  D <- rep(c(20, 40, 80), 100)
  WD <- rep(0.6, length(D))
  n <- 500
  a <- rnorm(n, 57.1, 4)
  sets <- data.frame(a = a, b = 0.73, k = 21.79)
  mod_sets <- customHD(~ a * D^b / (k + D^b), sets, sigma = 0.181)
  mod_one <- customHD(~ a * D^b / (k + D^b), c(a = 57.1, b = 0.73, k = 21.79), sigma = 0.181)
  res_sets <- AGBmonteCarlo(D = D, WD = WD, errWD = rep(0, length(D)), HDmodel = mod_sets, Dpropag = 0, n = n)
  res_one <- AGBmonteCarlo(D = D, WD = WD, errWD = rep(0, length(D)), HDmodel = mod_one, Dpropag = 0, n = n)
  # Similar mean, but a wider distribution of the stand total, as the error
  # in the parameters is shared by all trees
  expect_equal(res_sets$meanAGB, res_one$meanAGB, tolerance = 0.03)
  expect_gt(res_sets$sdAGB, 1.3 * res_one$sdAGB)
})

test_that("AGBmonteCarlo accepts a customHD model as HDmodel", {
  set.seed(2)
  D <- c(10, 30, 60)
  WD <- c(0.5, 0.6, 0.7)
  res <- AGBmonteCarlo(D = D, WD = WD, errWD = rep(0, 3), HDmodel = mc_hd,
    Dpropag = 0, n = 1000)
  expect_equal(dim(res$AGB_simu), c(3, 1000))
  # Chave et al. (2014) Eq. 4 with the mean height, within Monte Carlo error
  H_mean <- retrieveH(D, model = mc_hd)$H
  agb_det <- computeAGB(D, WD, H = H_mean)
  expect_equal(rowMeans(res$AGB_simu), agb_det, tolerance = 0.1)
})
