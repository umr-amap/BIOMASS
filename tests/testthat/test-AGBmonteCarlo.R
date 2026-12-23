data("NouraguesTrees")
data("NouraguesHD")

NouraguesTrees <- NouraguesTrees[1:100, ]

HDmodel <- modelHD(
  D = NouraguesHD$D,
  H = NouraguesHD$H,
  method = "log2",
  useWeight = TRUE, bayesian = FALSE
)

nIter <- 50

D <- NouraguesTrees$D

data("NouraguesCoords")
coord <- apply(NouraguesCoords[c("Long","Lat")] , 2, mean) # compute the mean of the corner coordinates

H <- predictHeight(as.matrix(D), HDmodel)

WD <- suppressMessages(suppressWarnings(getWoodDensity(NouraguesTrees$Genus, NouraguesTrees$Species)))

test_that("AGBmonteCarlo error", {
  
  expect_error(AGBmonteCarlo(D), "The WD and errWD arguments must be not NULL")

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD),
    "Input missing, you need to provide one of the following arguments"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H),
    "Cannot propagate height errors without information on associated errors"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H, n = 1500),
    "n cannot be smaller than 50 or larger than 1000"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H, n = 20),
    "n cannot be smaller than 50 or larger than 1000"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H, Dpropag = D[1:50]),
    "Dpropag should be set to one of these options"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H, coord = coord),
    "Too many input"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, coord = coord),
    "Too many input"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, coord = rbind(coord, coord)),
    "coord should be either"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, coord = coord, H = H, errH = 0),
    "Too many input"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, coord = coord, HDmodel = HDmodel),
    "Too many input"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H, errH = 0, HDmodel = HDmodel),
    "Too many input"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H, errH = seq(1, 10)),
    "H must be the same length as D and errH must be either one value or the same length as D"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H[1:10], errH = seq(1, 10)),
    "H must be the same length as D and errH must be either one value or the same length as D"
  )

  expect_error(
    AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD, H = H[1:10], errH = 0),
    "H must be the same length as D and errH must be either one value or the same length as D"
  )
})


test_that("AGB monte Carlo with HDmodel", {
  set.seed(10)
  AGB <- AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter)
  expect_length(AGB, 5)

  expect_length(AGB$meanAGB, 1)
  expect_type(AGB$meanAGB, "double")

  expect_length(AGB$medAGB, 1)
  expect_type(AGB$medAGB, "double")

  expect_length(AGB$sdAGB, 1)
  expect_type(AGB$sdAGB, "double")

  expect_length(AGB$credibilityAGB, 2)
  expect_type(AGB$credibilityAGB, "double")

  expect_equal(dim(AGB$AGB_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGB_simu), "matrix")
  expect_type(AGB$AGB_simu[1, 1], "double")
  
})

test_that("AGB monte Carlo with one value for errWD", {
  set.seed(10)
  AGB <- AGBmonteCarlo(D, WD = WD$meanWD, errWD = WD$sdWD[1], H = H, errH = 0)
  expect_length(AGB, 5)
})



test_that("AGB monte Carlo with H", {
  set.seed(10)
  AGB <- AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, H = H, errH = HDmodel$RSE, n = nIter)
  expect_length(AGB, 5)

  expect_length(AGB$meanAGB, 1)
  expect_type(AGB$meanAGB, "double")

  expect_length(AGB$medAGB, 1)
  expect_type(AGB$medAGB, "double")

  expect_length(AGB$sdAGB, 1)
  expect_type(AGB$sdAGB, "double")

  expect_length(AGB$credibilityAGB, 2)
  expect_type(AGB$credibilityAGB, "double")

  expect_equal(dim(AGB$AGB_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGB_simu), "matrix")
  expect_type(AGB$AGB_simu[1, 1], "double")
})


test_that("AGB monte Carlo with coord", {
  skip_on_cran()
  set.seed(10)
  AGB <- AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, coord = coord, n = nIter)
  expect_length(AGB, 5)

  expect_length(AGB$meanAGB, 1)
  expect_type(AGB$meanAGB, "double")

  expect_length(AGB$medAGB, 1)
  expect_type(AGB$medAGB, "double")

  expect_length(AGB$sdAGB, 1)
  expect_type(AGB$sdAGB, "double")

  expect_length(AGB$credibilityAGB, 2)
  expect_type(AGB$credibilityAGB, "double")

  expect_equal(dim(AGB$AGB_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGB_simu), "matrix")
  expect_type(AGB$AGB_simu[1, 1], "double")

})

test_that("AGBMonteCarlo with Dpropag", {
  set.seed(10)
  AGB <- AGBmonteCarlo(D,
    Dpropag = rnorm(length(D), mean = mean(D), sd = 0.1),
    WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter
  )
  expect_length(AGB, 5)

  expect_length(AGB$meanAGB, 1)
  expect_type(AGB$meanAGB, "double")

  expect_length(AGB$medAGB, 1)
  expect_type(AGB$medAGB, "double")

  expect_length(AGB$sdAGB, 1)
  expect_type(AGB$sdAGB, "double")

  expect_length(AGB$credibilityAGB, 2)
  expect_type(AGB$credibilityAGB, "double")

  expect_equal(dim(AGB$AGB_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGB_simu), "matrix")
  expect_type(AGB$AGB_simu[1, 1], "double")
})


test_that("AGB monte Carlo with Carbon", {
  
  set.seed(10)
  AGB <- AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter, Carbon = TRUE)
  expect_length(AGB, 5)

  expect_length(AGB$meanAGC, 1)
  expect_type(AGB$meanAGC, "double")

  expect_length(AGB$medAGC, 1)
  expect_type(AGB$medAGC, "double")

  expect_length(AGB$sdAGC, 1)
  expect_type(AGB$sdAGC, "double")

  expect_length(AGB$credibilityAGC, 2)
  expect_type(AGB$credibilityAGC, "double")

  expect_equal(dim(AGB$AGC_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGC_simu), "matrix")
  expect_type(AGB$AGC_simu[1, 1], "double")
})

test_that("AGB monte Carlo with Dlim", {
  set.seed(10)
  AGB <- AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter, Carbon = TRUE, Dlim = 20)
  expect_length(AGB, 5)

  expect_length(AGB$meanAGC, 1)
  expect_type(AGB$meanAGC, "double")

  expect_length(AGB$medAGC, 1)
  expect_type(AGB$medAGC, "double")

  expect_length(AGB$sdAGC, 1)
  expect_type(AGB$sdAGC, "double")

  expect_length(AGB$credibilityAGC, 2)
  expect_type(AGB$credibilityAGC, "double")

  expect_equal(dim(AGB$AGC_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGC_simu), "matrix")
  expect_type(AGB$AGC_simu[1, 1], "double")

  expect_equal(unique(which(AGB$AGC_simu == 0, arr.ind = TRUE)[, 1]), which(D < 20))
})


test_that("AGB with NA", {
  D[1:5] <- NA
  set.seed(10)
  
  expect_warning(AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter),
                   "To account for the error due to missing diameter values")
  
  AGB <- suppressWarnings(AGBmonteCarlo(D, Dpropag = "chave2004", WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter))

  expect_length(AGB$meanAGB, 1)
  expect_type(AGB$meanAGB, "double")

  expect_length(AGB$medAGB, 1)
  expect_type(AGB$medAGB, "double")

  expect_length(AGB$sdAGB, 1)
  expect_type(AGB$sdAGB, "double")

  expect_length(AGB$credibilityAGB, 2)
  expect_type(AGB$credibilityAGB, "double")

  expect_equal(dim(AGB$AGB_simu), c(length(D), nIter))
  expect_contains(class(AGB$AGB_simu), "matrix")
  expect_type(AGB$AGB_simu[1, 1], "double")

  expect_false(all(is.na(AGB$AGB_simu[1:5, ])))
  #expect_false(all(is.na(AGB$AGB_simu[1:6, ])))
})


test_that("With the plot value", {
  HDmodel <- modelHD(
    D = NouraguesHD$D,
    H = NouraguesHD$H,
    method = "log2",
    useWeight = TRUE,
    plot = NouraguesHD$plotId,
    bayesian = FALSE
  )

  WD <- suppressMessages(suppressWarnings(getWoodDensity(NouraguesHD$genus, NouraguesHD$species)))
  D <- NouraguesHD$D

  set.seed(2)
  AGB <- AGBmonteCarlo(D = D, WD = WD$meanWD, errWD = WD$sdWD, HDmodel = HDmodel, n = nIter)
  expect_equal(dim(AGB$AGB_simu), c(length(D), nIter))

})

test_that("AGBmonteCarlo works with one stem and H or HDmodel", {
  set.seed(10)
  AGB_H <- AGBmonteCarlo(D = 10, WD = 0.7, errWD = 0.15, H = 15, errH = 0.5, Dpropag = "chave2004", n = nIter)
  expect_length(AGB_H, 5)
  expect_equal(dim(AGB_H$AGB_simu), c(1, nIter))
  expect_contains(class(AGB_H$AGB_simu), "matrix")
  expect_true(is.finite(AGB_H$meanAGB))
  expect_true(is.finite(AGB_H$sdAGB) && AGB_H$sdAGB > 0)
  expect_equal(AGB_H$meanAGB, mean(AGB_H$AGB_simu[1, ]))

  set.seed(10)
  AGB_HD <- AGBmonteCarlo(D = 10, WD = 0.7, errWD = 0.15, HDmodel = HDmodel, Dpropag = 0.5, n = nIter)
  expect_length(AGB_HD, 5)
  expect_equal(dim(AGB_HD$AGB_simu), c(1, nIter))
  expect_contains(class(AGB_HD$AGB_simu), "matrix")
  expect_true(is.finite(AGB_HD$meanAGB))
  expect_true(is.finite(AGB_HD$sdAGB) && AGB_HD$sdAGB > 0)
  expect_equal(AGB_HD$meanAGB, mean(AGB_HD$AGB_simu[1, ]))

  set.seed(10)
  AGB_lim <- AGBmonteCarlo(D = 10, WD = 0.7, errWD = 0.15, H = 15, errH = 0.5, Carbon = TRUE, Dlim = 20, n = nIter)
  expect_equal(dim(AGB_lim$AGC_simu), c(1, nIter))
  expect_equal(AGB_lim$meanAGC, 0)
})

test_that("AGBmonteCarlo works with one stem and coord", {
  skip_on_cran()
  set.seed(10)
  AGB <- AGBmonteCarlo(D = 10, WD = 0.7, coord = c(15, -15), Dpropag = "chave2004", errWD = 0.15, n = nIter)
  expect_length(AGB, 5)
  expect_equal(dim(AGB$AGB_simu), c(1, nIter))
  expect_contains(class(AGB$AGB_simu), "matrix")
  expect_true(is.finite(AGB$meanAGB))
  expect_true(is.finite(AGB$sdAGB) && AGB$sdAGB > 0)
  expect_equal(AGB$meanAGB, mean(AGB$AGB_simu[1, ]))

  set.seed(10)
  AGB_mat <- AGBmonteCarlo(D = 10, WD = 0.7, coord = matrix(c(15, -15), nrow = 1), errWD = 0.15, n = nIter)
  expect_equal(dim(AGB_mat$AGB_simu), c(1, nIter))
  expect_true(is.finite(AGB_mat$sdAGB) && AGB_mat$sdAGB > 0)
})

closeAllConnections()
