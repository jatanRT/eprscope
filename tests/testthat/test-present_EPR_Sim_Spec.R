#
## ========================== Test for Present Sim. Spectra (DF Tests) ============================
#
## load package built-in EPR spectral
## data example:
data.file.path <-
  load_data_example(file =
    "TMPD_specelchem_accu_b.asc")
data.spectrum.expr <-
  readEPR_Exp_Specs(
    path_to_file = data.file.path,
    col.names = c("B_G","dIepr_over_dB"),
    qValue = 3500,
    origin = "winepr"
   )
#
## instrumental parameters for the spectrum,
## by the `WinEPR` spectrometer software
tmpd.params.file <-
  load_data_example(file =
    "TMPD_specelchem_accu_b.par")
#
## simulation of the TMPD radical cation
## EPR spectrum
data.spectrum.sim <-
  eval_sim_EPR_iso(
    g.iso = 2.00304,
    instrum.params = NULL,
    path_to_dsc_par = tmpd.params.file,
    origin = "winepr",
    nuclear.system = list(
      list("14N", 2, 19.625),
      list("1H", 4, 5.496),
      list("1H", 12, 19.496)
    ),
  lineGL.DeltaB = list(0.53, 0.50), # in G
  lineG.content = 0.4,
)
#
test_that(" Intensity of simulated spectrum matches that ot the Experimental one. ", {
  #
  ## data frame
  tmpd.sim.present.df.a <-
    present_EPR_Sim_Spec(
      data.spectr.expr = data.spectrum.expr,
      data.spectr.sim = data.spectrum.sim$df,
      Intensity.shift.ratio = NULL,
      output.df = TRUE
    )$df
  #
  ## list (check also plot)
  tmpd.sim.present.b <-
    present_EPR_Sim_Spec(
      data.spectr.expr = data.spectrum.expr,
      data.spectr.sim = data.spectrum.sim$df,
      Intensity.sim.factor = 0.5,
      Intensity.shift.ratio = NULL,
      output.df = TRUE
    )
  #
  ## checking data frames
  expect_equal(
    tmpd.sim.present.df.a$Norm_dIeprSim_over_dB,
    tmpd.sim.present.df.a$dIepr_over_dB,
    tolerance = 0.15
  )
  #
  expect_equal(
    tmpd.sim.present.b$df$Norm_dIeprSim_over_dB,
    tmpd.sim.present.b$df$dIepr_over_dB,
    tolerance = 0.15
  )
  #
  expect_equal(
    tmpd.sim.present.b$df$dIeprSim_over_dB,
    tmpd.sim.present.b$df$dIepr_over_dB * 0.5,
    tolerance = 0.15
  )
  #
  ## checking the data plot
  expect_equal(
    tmpd.sim.present.b$plot@data$dIeprSim_over_dB,
    tmpd.sim.present.b$df$dIepr_over_dB * 0.5,
    tolerance = 0.15
  )
  expect_equal(
    tmpd.sim.present.b$plot@layers$geom_line...2$mapping$colour,
    "Simulation"
  )
  #
  expect_equal(
    tmpd.sim.present.b$plot@layers$geom_line$mapping$colour,
    "Experiment"
  )
  #
})
