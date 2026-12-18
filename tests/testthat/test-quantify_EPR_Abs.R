#
## --------------------------- Tests for EPR Quantitative Analysis -------------------------
#
## first of all load the experimental file example
## to read the parameters
aminoxyl.rad.path.params <-
  load_data_example(file = "Aminoxyl_radical_a.DSC")
aminoxyl.rad.params <-
  readEPR_params_tabs(aminoxyl.rad.path.params)$params
#
## load the experimental data file
aminoxyl.rad.path.data <-
  load_data_example(file = "Aminoxyl_radical_a.DTA")
aminoxyl.rad.data.01 <-
  readEPR_Exp_Specs(
    path_to_file = aminoxyl.rad.path.data,
    qValue = aminoxyl.rad.params %>%
      dplyr::filter(Parameter == "QValue") %>%
      dplyr::pull(Value)
  )
#
QVal <- aminoxyl.rad.params %>%
  dplyr::filter(Parameter == "QValue") %>%
  dplyr::pull(Value) ## QVal = 2100
#
## ...and without Q (`qValue`)
aminoxyl.rad.data.02 <-
  readEPR_Exp_Specs(path_to_file = aminoxyl.rad.path.data)
#
## integration of aminoxyl radical data without
## specifying Q-Value
aminoxyl.rad.integ.02 <-
  eval_integ_EPR_Spec(
    data.spectr = aminoxyl.rad.data.02,
    Blim = c(3400,3570),
    correct.integ = TRUE,
    BpeaKlim = c(3464.607,3524.747),
    poly.degree = 4,
    sigmoid.integ = TRUE
  )
#
aminoxyl.sigmoid.integ.02 <-
  max(aminoxyl.rad.integ.02$sigmoid_Integ)
#
## integration of aminoxyl radical data with
## the specific Q-Value
aminoxyl.rad.integ.01 <-
  eval_integ_EPR_Spec(
    data.spectr = aminoxyl.rad.data.01,
    Blim = c(3400,3570),
    correct.integ = TRUE,
    BpeaKlim = c(3464.607,3524.747),
    poly.degree = 4,
    sigmoid.integ = TRUE
  )
#
aminoxyl.sigmoid.integ.01 <-
  max(aminoxyl.rad.integ.01$sigmoid_Integ)
#
test_that("Sigmoid integral value of aminoxyl is close to that obtained by the Xenon software. ", {
  #
  xenon.sigmoid.integ <- 25.00 ## Double integral obtained by Xenon software
  #
  expect_equal(aminoxyl.sigmoid.integ.02 / aminoxyl.sigmoid.integ.01, QVal,tolerance = 1)
  expect_lt(aminoxyl.sigmoid.integ.02 / xenon.sigmoid.integ, 1.12)
  #
})
#
test_that("Amount of aminoxyl is close to that obtained by the Xenon software. ",{
  #
  xenon.concentration <- 1e-4 # M (mol * dm^{-3})
  xenon.total.spins <- 6.8e+14
  #
  ## volume of the hirschmann capillary in cm^3
  id.capill <- 0.78 # mm
  Volume.capill <- (id.capill * 0.1 / 2)^2 * pi * 2.3
  #
  ## sample height within the capillary
  sample.height <- 23 # mm
  #
  ## qValue already considered
  aminoxyl.rad.quant.01 <-
    quantify_EPR_Abs(
      integ.sigmoid.max = aminoxyl.sigmoid.integ.01,
      path_to_dsc_par = aminoxyl.rad.path.params,
      origin = "xenon",
      tube.sample.id.mm = id.capill, ## Hirschmann capillary
      qValue = NULL,
      fill.sample.h.mm = sample.height
    )
  #
  ## qValue not considered (ab inition)
  aminoxyl.rad.quant.02 <-
    quantify_EPR_Abs(
      integ.sigmoid.max = aminoxyl.sigmoid.integ.02,
      path_to_dsc_par = aminoxyl.rad.path.params,
      origin = "xenon",
      tube.sample.id.mm = id.capill, ## Hirschmann capillary
      qValue = QVal,
      fill.sample.h.mm = sample.height
    )
  #
  expect_lt(abs(aminoxyl.rad.quant.01$cM - xenon.concentration),1.1e-5) ## concentration
  expect_equal(aminoxyl.rad.quant.01$Vcm3,Volume.capill,tolerance = 1e-7) ## volume
  ## total amount of spins
  expect_equal(
    aminoxyl.rad.quant.01$N.per.cm3 * aminoxyl.rad.quant.01$Vcm3,
    xenon.total.spins,
    tolerance = 5e+13
  )
  ## comparison with Q and without Q
  expect_equal(aminoxyl.rad.quant.01$cM,aminoxyl.rad.quant.02$cM,tolerance = 1e-7)
  #
})
