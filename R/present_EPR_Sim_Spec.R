#
#' A Comparison of the Experimental and Simulated Forms of EPR Spectra
#'
#'
#' @family Visualizations and Graphics
#'
#'
#' @description
#'   Presenting experimental as well as simulated/fitted EPR spectra together
#'   in one \href{https://ggplot2.tidyverse.org/}{ggplot2} object. They are visualized
#'   in two possible modes. Despite the fact that quite often two spectra are compared in overlay mode,
#'   sometimes it is rather difficult to figure out differences between the experimental
#'   and the simulated EPR spectrum by such manner (the details can be "hidden" in overlays).
#'   Therefore, there is also an option to offset the EPR simulated spectrum underneath the experimental
#'   one, see argument \code{Intensity.shift.ratio}. For better presentation, the maximum-minimum
#'   intensity difference, of the simulated spectrum, is automatically scaled onto
#'   the experimental one.
#'
#'
#' @param data.spectr.expr Data frame object related to experimental spectrum, including the magnetic flux
#'   density (in \code{mT} or \code{G}) column, which can be labeled as \code{B_mT}
#'   in mT (or \code{B_G} in gauss), and the intensity column such as \code{dIepr_over_dB}, where
#'   the \code{index} column can be included as well. The same object (data frame) can be used for both
#'   \code{data.spectr.sim} and \code{data.spectr.expr} if all required variables/columns are present.
#' @param data.spectr.sim Data frame object related to simulated spectrum including the magnetic flux
#'   density (in \code{mT} or \code{G}) column, which can be labeled as \code{Bsim_mT}
#'   in mT (or \code{Bsim_G} in gauss), and the intensity column such as \code{dIeprSim_over_dB}.
#'   These column names are acquired automatically if function like the \code{\link{readEPR_Sim_Spec}}
#'   or the \code{\link{eval_sim_EPR_iso}} is used to get the simulated spectrum data in ASCII.
#'   The same object (data frame) can be used for both
#'   \code{data.spectr.sim} and \code{data.spectr.expr} if all required variables/columns are present.
#' @param B.unit Character string, pointing to unit of magnetic flux density (coming from the original
#'   datasets) which is to be presented on \eqn{B}-axis of the EPR spectrum.
#'   Strings like \code{"G"} (`Gauss`) (\strong{default}) or \code{"mT"} (`millitesla`) can be used.
#' @param Blim Numeric vector, magnetic flux density in \code{mT}/\code{G}
#'   corresponding to lower and upper visual limit of the selected \eqn{B}-region,
#'   such as \code{Blim = c(3495.4,3595.4)}. \strong{Default}: \code{Blim = NULL} (corresponding to the entire
#'   \eqn{B}-range of both EPR spectra).
#' @param Intensity.expr Character string, referring to intensity column name if other
#'   than \code{dIepr_over_dB} name/label is used (e.g. for integrated spectra),
#'   \strong{default}: \code{Intesity = "dIepr_over_dB"}.
#' @param Intensity.sim Character string, referring to intensity column name of the simulated spectrum
#'   if other than \code{dIeprSim_over_dB} name/label is used (e.g. for integrated spectra),
#'   \strong{default}: \code{Intesity = "dIeprSim_over_dB"}, which is automatically set if
#'   the \code{\link{readEPR_Sim_Spec}} function is used to read the spectrum in ASCII.
#' @param Intensity.shift.ratio Numeric (\strong{CANNOT BE \code{0}}), showing how 'far' is the simulated
#'   EPR spectrum presented underneath the experimental one. The lower the ratio, the 'deeper' the simulated
#'   spectrum offset, \strong{default}: \code{Intensity.shift.ratio = 1.2}, other common
#'   values : \code{0.6},\code{0.8}, \code{1.2},\code{1.1}. If the \code{Intensity.shift.ratio = NULL},
#'   BOTH SPECTRA ARE PRESENTED IN OVERLAY MODE !
#' @param Intensity.sim.factor Numeric value \eqn{\leq 1}, corresponding to multiplication of normalized intensity
#'   of the simulated spectrum in order to present the sim. spectrum with a lower intensity than that of the normalized one,
#'   i.e. the presented simulated spectrum intensity is not normalized on the experiment. \strong{Default}:
#'   \code{Intensity.factor = 1} (normalized intensity is presented). If e.g. \code{Intensity.factor = 0.5},
#'   the simulated spectrum intensity is presented as a half of the experimental one, however the normalized
#'   sim. intensity is still available as a variable/column within the returned data frame (\code{df},
#'   see the \code{Value}) and the actual/updated simulated intensity corresponds to \code{df[[Intensity.sim]]}
#'   variable/column.
#' @param B.shift Numeric, difference between the \eqn{B_{center}} of simulated and experimental spectrum,
#'   that can be caused by switching ON the Teslameter. It refers to simulated spectrum, \strong{default}:
#'   \code{B.shift = 0} (\strong{NOTE}: It depends on the \code{B} parameter. If \code{B.unit = "mT"} =>
#'   \code{B.shift} must be in \code{mT}, or if \code{B.unit = "G"} then \code{B.shift} must be in \code{G}).
#' @param lineSpecs.form Character string, describing either \code{"derivative"} (\strong{default})
#'   or \code{"integrated"} (i.e. \code{"absorption"} or sigmoid-integrated, which can be used as well)
#'   line form of the analyzed EPR spectrum/data.
#' @param line.color.expr Character string, line color to plot simple EPR spectrum. All \code{ggplot2}
#'   compatible colors are allowed (see also \code{\link{plot_EPR_Specs}}), \strong{default}:
#'   \code{line.color = "red"}, should be different from \code{line.color.sim}.
#' @param line.color.sim Character string, line color to plot simple EPR spectrum. All \code{ggplot2}
#'   compatible colors are allowed, \strong{default}: \code{line.color = "blue"}, should be different
#'   from \code{line.color.expr}.
#' @param line.width Numeric, linewidth of the plot line in \code{mm}, \strong{default}:
#'   \code{line.width = 0.75}.
#' @param output.df Logical, whether the data frame, corresponding to graphic spectra comparison
#'   (this actually corresponds to merging of the above-mentioned data frames
#'   by \code{\link[dplyr:bind]{dplyr::bind_cols}}) should be returned as well (\code{output.df = TRUE}).
#'   In such case, the output is \code{list} containing plot (\code{list$plot}) as well as
#'   the data frame (\code{list$df}). However, the \strong{default} is \code{output.df = FALSE},
#'   i.e. only graphical representation is shown.
#'
#'
#' @return Plot object of the experimental and the simulated EPR (in derivative or integrated form)
#'   spectrum or \code{list} consisting of \code{plot} and the corresponding data frame \code{df}.
#'   Any output plot corresponds to simple \code{ggplot2} object and can be combined with a desired \code{theme}
#'   (e.g. with \code{\link{plot_theme_NoY_ticks}}, see also \code{Examples}).
#'
#'
#' @examples
#' ## load package built-in EPR spectral
#' ## data example:
#' data.file.path <-
#'   load_data_example(file =
#'     "TMPD_specelchem_accu_b.asc")
#' data.spectrum.expr <-
#'   readEPR_Exp_Specs(
#'     path_to_file = data.file.path,
#'     col.names = c("B_G","dIepr_over_dB"),
#'     qValue = 3500,
#'     origin = "winepr"
#'    )
#' #
#' ## instrumental parameters for the spectrum,
#' ## by the `WinEPR` spectrometer software
#' tmpd.params.file <-
#'   load_data_example(file =
#'     "TMPD_specelchem_accu_b.par")
#' #
#' ## simulation of the TMPD radical cation
#' ## EPR spectrum
#' data.spectrum.sim <-
#'   eval_sim_EPR_iso(
#'     g.iso = 2.00304,
#'     instrum.params = NULL,
#'     path_to_dsc_par = tmpd.params.file,
#'     origin = "winepr",
#'     nuclear.system = list(
#'       list("14N", 2, 19.625),
#'       list("1H", 4, 5.496),
#'       list("1H", 12, 19.496)
#'     ),
#'   lineGL.DeltaB = list(0.53, 0.50), # in G
#'   lineG.content = 0.4,
#' )
#' #
#' ## comparison of both spectra
#' ## by the simulated spectrum offset
#' ## and narrower B-range
#' present_EPR_Sim_Spec(
#'   data.spectr.expr = data.spectrum.expr,
#'   data.spectr.sim = data.spectrum.sim$df,
#'   Blim = c(3450,3550)
#' ) + plot_theme_NoY_ticks(legend.text =
#'            ggplot2::element_text(size = 13)
#'            )
#' #
#' ## comparison of both spectra
#' ## in overlay mode
#' present_EPR_Sim_Spec(
#'   data.spectr.expr = data.spectrum.expr,
#'   data.spectr.sim = data.spectrum.sim$df,
#'   Intensity.shift.ratio = NULL,
#' ) + plot_theme_NoY_ticks(legend.text =
#'            ggplot2::element_text(size = 13)
#'            )
#' #
#' ## comparison of both spectra
#' ## in overlay mode with intensity factor
#' ## smaller than 1
#' present_EPR_Sim_Spec(
#'   data.spectr.expr = data.spectrum.expr,
#'   data.spectr.sim = data.spectrum.sim$df,
#'   Intensity.sim.factor = 0.54,
#'   Intensity.shift.ratio = NULL,
#' ) + plot_theme_NoY_ticks(legend.text =
#'            ggplot2::element_text(size = 13)
#'            )
#' #
#' ## returned simulated (+ fitted) TMPD radical
#' ## cation spectrum by MATLAB-EasySpin,
#' ## loading simulation parameters
#' path.mat.tmpd.easyspin <-
#'   load_data_example(file =
#'     "TMPD_specelchem_accu_b.mat")
#' #
#' ## generating data frame using
#' ## the `.mat` file
#' df.sim.tmpd.easyspin <-
#'   data.frame(
#'     Bsim_G = readMAT_params_file(
#'       path.mat.tmpd.easyspin,
#'       str.var = "B"
#'     ),
#'     dIeprSim_over_dB = readMAT_params_file(
#'       path.mat.tmpd.easyspin,
#'       str.var = "fit1",
#'       field.var = "fit"
#'     )
#'   ) %>% dplyr::mutate(Bsim_mT = Bsim_G * 0.1)
#' #
#' ## comparison of EasySpin simulated/fitted
#' ## and experimental spectrum
#' present.easyspin <- present_EPR_Sim_Spec(
#'   data.spectr.expr = data.spectrum.expr,
#'   data.spectr.sim = df.sim.tmpd.easyspin,
#'   Blim = c(3450,3550),
#'   output.df = TRUE
#' )
#' #
#' ## corresponding plot
#' present.easyspin$plot +
#'   ggplot2::labs(title = "EasySpin EPR Spectrum Fit") +
#'   plot_theme_NoY_ticks(legend.text =
#'            ggplot2::element_text(size = 13)
#'            )
#' #
#' ## preview of the corresponding data frame
#' head(present.easyspin$df)
#' #
#' ## parameters for the EasySpin
#' ## simulated/fitted EPR spectrum
#' data.sim.tmpd.easyspin <-
#'   readMAT_params_file(
#'     path.mat.tmpd.easyspin,
#'     str.var = "fit1"
#'   )
#' #
#' data.sim.tmpd.easyspin$pfit.full
#' #
#' ## differences between As (in MHz) and gs
#' ## (EasySpin - eprscope)
#' ## diff(g-value)
#' abs(
#'   data.sim.tmpd.easyspin$pfit.full[1] -
#'   2.00304
#' )
#' #
#' ## diff(A(2 x 14N, MHz))
#' abs(
#'   data.sim.tmpd.easyspin$pfit.full[2] -
#'   19.625
#' )
#' #
#' ## diff(A(4 x 1H, MHz))
#' abs(
#'   data.sim.tmpd.easyspin$pfit.full[3] -
#'   5.496
#' )
#' #
#' ## diff(A(12 x 1H, MHz))
#' abs(
#'   data.sim.tmpd.easyspin$pfit.full[4] -
#'   19.496
#' )
#'
#'
#' @export
#'
#'
#'
present_EPR_Sim_Spec <- function(data.spectr.expr,
                                 data.spectr.sim,
                                 B.unit = "G",
                                 Blim = NULL,
                                 Intensity.expr = "dIepr_over_dB",
                                 Intensity.sim = "dIeprSim_over_dB",
                                 Intensity.shift.ratio = 1.2, ## ca be also `NULL`
                                 Intensity.sim.factor = 1,
                                 B.shift = 0,
                                 lineSpecs.form = "derivative",
                                 line.color.expr = "red",
                                 line.color.sim = "blue",
                                 line.width = 0.75,
                                 output.df = FALSE) {
  #
  ## 'Temporary' processing variables
  B <- NULL
  . <- NULL
  #
  ## condition for data frame(s), whether they are different
  ## or can be defined by same df
  if (identical(data.spectr.expr, data.spectr.sim)) {
    #
    ## Use one of the data frames
    both.spectr.data <- data.spectr.expr
    #
  } else {
    #
    # condition, having equal number of points/observations:
    if (nrow(data.spectr.expr) != nrow(data.spectr.sim)) {
      stop(" Experimental and simulated spectrum differ in number of points !!\n
         Please, provide the same resolution/number of points for both spectra !! ")
    } else {
      #
      ## Join both tables/data frames
      both.spectr.data <-
        dplyr::bind_cols(data.spectr.expr,data.spectr.sim)
    }
  }
  #
  ## Differences in intensity extremes:
  diff_Intens_expr <-
    max(both.spectr.data[[Intensity.expr]]) -
    min(both.spectr.data[[Intensity.expr]])
  diff_Intens_sim <-
    max(both.spectr.data[[Intensity.sim]]) -
    min(both.spectr.data[[Intensity.sim]])
  #
  ## Ratio of both above:
  Intens_ratio <- diff_Intens_sim / diff_Intens_expr
  #
  ## scaling the Sim. EPR spectrum intensity to match
  ## the Exp. one (new column `Norm_...`):
  if (Intens_ratio != 1) {
    both.spectr.data[[paste0("Norm_", Intensity.sim)]] <-
      both.spectr.data[[Intensity.sim]] / Intens_ratio
    both.spectr.data[[paste0("Norm_", Intensity.sim)]] <-
      both.spectr.data[[paste0("Norm_", Intensity.sim)]]
  } else {
    both.spectr.data[[paste0("Norm_", Intensity.sim)]] <-
      both.spectr.data[[Intensity.sim]]
  }
  #
  ## additional intensity multiply by a factor <= 1
  ## in order to be more flexible to present
  ## optional simulation component(s) with lower intensities
  if (Intensity.sim.factor < 0 || Intensity.sim.factor > 1) {
    stop(" The `Intensity.sim.factor` argument must positive and <= 1 ! ")
  }
  if (Intensity.sim.factor != 1) {
    both.spectr.data[[Intensity.sim]] <-
      both.spectr.data[[paste0("Norm_", Intensity.sim)]] *
      Intensity.sim.factor
  }
  #
  ## Shift the Sim. spectrum below the Exp. one
  if (is.null(Intensity.shift.ratio)){
    #
    both.spectr.data[[paste0("Norm_", Intensity.sim)]] <-
      both.spectr.data[[paste0("Norm_", Intensity.sim)]]
    #
  } else {
    #
    both.spectr.data[[paste0("Norm_", Intensity.sim)]] <-
      both.spectr.data[[paste0("Norm_", Intensity.sim)]] -
      diff_Intens_expr / Intensity.shift.ratio
    #
    if (Intensity.sim.factor != 1) {
      both.spectr.data[[Intensity.sim]] <-
        both.spectr.data[[Intensity.sim]] -
        diff_Intens_expr / Intensity.shift.ratio
    }
  }
  #
  ## Shift the B of the simulated spectrum (B/g-factor
  ## can be slightly shifted in MATLAB output),
  ## first of all check if the "Bsim_..." column/variable
  ## is already present
  if (isFALSE(any(grepl("Bsim",names(both.spectr.data))))) {
    #
    ## generate new column + shift those values
    both.spectr.data[[paste0("Bsim_", B.unit)]] <-
      both.spectr.data[[paste0("B_", B.unit)]]
    #
    both.spectr.data[[paste0("Bsim_", B.unit)]] <-
      both.spectr.data[[paste0("Bsim_", B.unit)]] + B.shift
  } else {
    both.spectr.data[[paste0("Bsim_", B.unit)]] <-
      both.spectr.data[[paste0("Bsim_", B.unit)]] + B.shift
  }
  #
  ## New data frame with both spectra
  ## (select only required columns/variables)
  both.spectr.data <- both.spectr.data %>%
    dplyr::select(
      dplyr::all_of(
        c(paste0("Bsim_", B.unit),
          paste0("B_",B.unit),
          Intensity.sim,
          Intensity.expr,
          paste0("Norm_",Intensity.sim))
      )
    )
  #
  ## for Blim check the min and max of both B variables (columns)
  Bmin.sim <- min(both.spectr.data[[paste0("Bsim_", B.unit)]])
  Bmin.expr <- min(both.spectr.data[[paste0("B_",B.unit)]])
  Bmax.sim <- max(both.spectr.data[[paste0("Bsim_", B.unit)]])
  Bmax.expr <- max(both.spectr.data[[paste0("B_",B.unit)]])
  #
  #                   |
  #                  \/
  B.min <- min(c(Bmin.expr,Bmin.sim))
  B.max <- max(c(Bmax.expr,Bmax.sim))
  #
  ## definition/condition for the `Blim`
  Blim <- if (is.null(Blim)) c(B.min,B.max) else Blim
  #
  ## B (x) label for the plot:
    xlab <- bquote(italic(B) ~ "(" ~ .(B.unit) ~ ")")
  #
  ## Intensity (y) label depending on intensity (derivative, integrated...)
  if (grepl("deriv|Deriv",lineSpecs.form)) {
    ylab <- bquote(d * italic(I)[EPR] ~ "/" ~ d * italic(B) ~ ~"(" ~ p.d.u. ~ ")")
  }
  if (grepl("integ|Integ|absorpt|Absorpt",lineSpecs.form)) {
    ylab <- bquote(italic(Intensity) ~ ~"(" ~ p.d.u. ~ ")")
  }
  #
  # condition for corresponding EPR spectrum color
  if (line.color.expr == line.color.sim) {
    message(" Experimental and simulated spectrum possess the same `line.color`.\n
            Use different colors to distinguish between both EPR spectra !! ")
  }
  #
  ## plot variable:
  simulation.plot <- both.spectr.data %>%
    ggplot() +
    geom_line(
      aes(
        x = .data[[paste0("B_", B.unit)]],
        y = .data[[Intensity.expr]],
        color = "Experiment"
      ),
      linewidth = line.width
    ) +
    geom_line(
      aes(
        x = .data[[paste0("Bsim_", B.unit)]],
        y = switch (
          2 - (Intensity.sim.factor != 1),
          .data[[Intensity.sim]],
          .data[[paste0("Norm_",Intensity.sim)]]
        ),
        color = "Simulation"
      ),
      linewidth = line.width
    ) +
    scale_color_manual(
      values = c(
        line.color.expr,
        line.color.sim
      ),
      breaks = c("Experiment", "Simulation")
    ) +
    labs(
      color = "",
      x = xlab,
      y = ylab
    ) +
    coord_cartesian(xlim = Blim)
  #
  ## if the entire table/table should be included
  if (isTRUE(output.df)) {
    #
    ## filter `both.spectr.data` accoring to `Blim`
    both.spectr.data <- both.spectr.data %>%
      dplyr::filter(
        dplyr::between(
          .data[[paste0("B_",B.unit)]],
          Blim[1],Blim[2]
        )
      )
    #
    SimPlotPlusTable <- list(plot = simulation.plot,
                             df = both.spectr.data)
  } else {
    SimPlotPlusTable <- simulation.plot
  }
  #
  return(SimPlotPlusTable)
  #
}
