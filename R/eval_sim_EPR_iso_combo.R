#'
#' Simulation of Isotropic EPR Spectra Consisting of Several Components
#'
#'
#' @family Simulations and Optimization
#'
#'
#' @description
#'   This is an extension of the "basic" EPR simulation provided by the \code{\link{eval_sim_EPR_iso}} function,
#'   where one can combine several simulated EPR spectra (components), even with (partial) overlay,
#'   into one spectrum corresponding to sum of all those components. Such processing might be useful for the simulation
#'   of EPR spectra with satellites, especially of those consisted of naturally occurring
#'   isotopes, like the one presented in \code{Examples}.
#'
#'
#' @inheritParams eval_sim_EPR_iso
#' @param radicals.system Nested/Complex list with the elements corresponding to simulation parameters for each EPR
#'   spectral component/element. For an individual list (radical/element), the structure below must be followed:
#'   \tabular{ll}{
#'   \code{g.iso} \tab numeric value, guess of the isotropic \emph{g}-factor  \cr
#'   \code{nuclear.system} \tab list, containing information about the interacting nuclei (can be also \code{NULL}),
#'   e.g. \code{list("14N", 1, 45)}, also nested list (like \code{list(list("1H",2,24),list("14N",1,45))}),
#'   if more than one group of equivalent nuclei is considered, can be used as well
#'   (for details, please refer to the \code{\link{eval_sim_EPR_iso}} documentation) \cr
#'   \code{natur.abund} \tab logical, whether the natural abundance of interacting nuclei is considered
#'   for the calculation (see the \code{\link{eval_sim_EPR_iso}} documentation) \cr
#'   \code{lineG.content} \tab numeric value (between \code{0} and \code{1}), referring to the content
#'   of Gaussian line form \cr
#'   \code{lineGL.DeltaB} \tab list of two values (can also contain \code{NULL}), corresponding
#'   to \emph{Gaussian} and \emph{Lorentzian} linewidths, respectively (see the \code{\link{eval_sim_EPR_iso}}
#'   for details), e.g. \code{list(0.5,0.5)} or \code{list(0.5,NULL)} \cr
#'   \code{Intensity.sim.factor} \tab numeric factor, multiplication of simulated intensity for better agreement
#'   with the observation/experiment \cr
#'   }
#'   Therefore, the individual lists might be defined as environmental variables prior to own simulation like
#'   already presented in \code{Examples}, e.g. \code{Radical01 <- list(g.iso = 2.0059,nuclear.system = list("14N",1,45),
#'   natur.abund = TRUE,lineG.content = 0.6,lineGL.DeltaB = list(0.5,0.4),Intensity.sim.factor = 0.8)}.
#'   Finally, the the own simulation
#'   can be called by the \code{eval_sim_EPR_iso_combo(radicals.system = list(Radical01,Radical02))}
#'   (for the two radicals/components, see also \code{Examples}).
#' @param plot.sim.interact Character string, indicating the interactive plot outputs, to visualize either individual
#'   \code{"components"} or \code{"sum"} of all components. As \strong{default}, the interactive plot is switched
#'   off (\code{plot.sim.interact = NULL}).
#'
#'
#' @return List of the following data frames and plots in case of
#'   \code{plot.sim.interact = NULL} =>
#'    \describe{
#'    \item{df}{Long-format data frame with the simulated EPR spectral
#'     components \code{Radical_A}, \code{Radical_B}, \code{Radical_C}, ...
#'     (e.g. representing the individual radicals) as a categorical variable
#'     + magnetic flux density, intensity as well as their sigmoid integral
#'     column/variable.}
#'     \item{df.areas}{Data frame with the simulation components \code{Radical_A}, \code{Radical_B},
#'     \code{Radical_C}...and their corresponding double/single integrals (or \code{areas}) as well as
#'     relative ratios to the overall integral sum (\code{weighted_areas}).}
#'     \item{df.sum}{Data frame with the overall intensity (+ magnetic flux density)
#'     as well as integral sum from all simulation components.}
#'     \item{plot.components}{Overlay plot object with all simulated components and their
#'     corresponding intensities defined by the \code{Intensity.sim.factor}.}
#'     \item{plot.sum}{Plot object, displaying the sum of all simulation components.}
#'    }
#'   If \code{plot.sim.interact} is activated (i.e. possesses either \code{"components"}
#'   or \code{"sum"} values) interactive plots (based on \code{plotly}) are presented either with
#'   all individual components or with the overall simulated EPR spectrum sum, respectively.
#'
#'
#' @examples
#' ## Simulation of EPR spectrum of TEMPO (aminoxyl)
#' ## radical with 13C satellites and hyperfine coupling
#' ## constants A(1 x 14N) = 48 MHz, A(1 x 13C) = 18.2 MHz,
#' ## the latter 13C may appear on 4 different
#' ## positions (methyl carbons) => therefore the overall
#' ## probability to find it at any position is
#' ## approx. 4,4% (1.1% per one 13C), the additional
#' ## two quaternary α-Carbons are not considered
#' ## see e.g. https://doi.org/10.1016/j.mencom.2014.09.018,
#' #
#' ## individual components/radicals
#' Component01 <- list(
#'   g.iso = 2.0059,
#'   nuclear.system = list("14N",1,48),
#'   natur.abund = FALSE,
#'   lineG.content = 1,
#'   lineGL.DeltaB = list(1.3,NULL),
#'   Intensity.sim.factor = 0.956 / 3
#' )
#' #
#' Component02 <- list(
#'   g.iso = 2.0059,
#'   nuclear.system =
#'     list(list("14N",1,48),
#'          list("13C",1,18.2)
#'     ),
#'   natur.abund = FALSE,
#'   lineG.content = 1,
#'   lineGL.DeltaB = list(1.3,NULL),
#'   Intensity.sim.factor = 0.044 / 6
#' )
#' #
#' ## simulation
#' sim.tempo.13c <-
#'   eval_sim_EPR_iso_combo(
#'     radicals.system = list(
#'       Component01,
#'       Component02
#'     )
#'   )
#' #
#' ## simulated spectrum/plot:
#' sim.tempo.13c$plot.sum +
#' ggplot2::coord_cartesian(xlim = c(3425,3550))
#' #
#' ## ...and the corresponding data frame:
#' options(pillar.sigfig = 5) ## prevent rounding
#' #
#' tempo.df.sum <- sim.tempo.13c$df.sum
#' tempo.df.sum[1000:1005, ]
#' #
#' ## data frame with all components:
#' sim.tempo.13c$df[1000:1005,]
#' #
#' ## areas/integrals
#' sim.tempo.13c$df.areas
#' #
#' #
#' ## Simulation of BMPO spin trap *OH radical
#' ## adduct consisting of two diastereomers (A,B),
#' ## see at https://doi.org/10.1016/S0891-5849(01)00619-0
#' #
#' ## indivudual components/diastereomers
#' DiastereomerA <- list(
#'   g.iso = 2.005,
#'   nuclear.system =
#'     list(
#'       list("14N",1,38.06),# 13.6 G
#'       list("1H",1,34.52), # 12.3 G
#'       list("1H",1,1.85)   # 0.70 G
#'       ),
#'   natur.abund = TRUE,
#'   lineG.content = 1,
#'   lineGL.DeltaB = list(1.05,NULL),
#'   Intensity.sim.factor = 0.816
#' )
#' #
#' DiastereomerB <- list(
#'   g.iso = 2.005,
#'   nuclear.system =
#'     list(
#'       list("14N",1,37.8), # 13.5 G
#'       list("1H",1,42.96), # 15.3 G
#'       list("1H",1,1.74)   # 0.60 G
#'       ),
#'   natur.abund = TRUE,
#'   lineG.content = 1,
#'   lineGL.DeltaB = list(1.05,NULL),
#'   Intensity.sim.factor = 0.184
#' )
#' #
#' ## simulation
#' sim.hobmpo.spec <-
#'   eval_sim_EPR_iso_combo(
#'     radicals.system = list(
#'       DiastereomerA,
#'       DiastereomerB
#'     )
#'   )
#' #
#' ## preview of both components and the overall
#' ## EPR simulation, using
#' ## the `{patchwork}` R package,
#' ## see also at
#' ## https://patchwork.data-imaginist.com/
#' library(patchwork)
#' (sim.hobmpo.spec$plot.sum +
#'  ggplot2::coord_cartesian(xlim = c(3420,3560))
#' ) + (sim.hobmpo.spec$plot.components +
#'     ggplot2::coord_cartesian(xlim = c(3420,3560))
#' ) + patchwork::plot_layout(
#'   ncol = 1,
#'   axis_titles = "collect"
#' )
#' #
#' ## ...and the corresponding areas/integrals
#' sim.hobmpo.spec$df.areas
#'
#'
#' @export
#'
#'
#' @importFrom tidyr pivot_wider
eval_sim_EPR_iso_combo <- function(instrum.params =
                                      c(Bcf = 3500,
                                        Bsw = 200,
                                        Npoints = 2048,
                                        mwGHz = 9.8),
                                    B.unit = "G", ## default
                                    path_to_dsc_par = NULL, ## default
                                    origin = NULL, ## default
                                    radicals.system, ## list of all radicals (see commented structure below)
                                    lineSpecs.form = "derivative", ## default additional see `sim` function
                                    Intensity.sim = "dIeprSim_over_dB", ## default
                                    plot.sim.interact = NULL){ ## default or "components" or "sum"
  #
  ## 'Temporary' processing variables:
  Sim_sigmoid_Integs <- NULL
  weighted_Sim_areas <- NULL
  #
  if (length(radicals.system) > 3) {
    message(" Number of EPR simulation components is higher than 3 !!\n
                Please, be aware of such a high number of corresponding radicals,\n
                which must conform to chemical reality. Is the presence of all those\n
                components/radicals supported by any additional structural evidence ?\n
                Do you have evidences by e.g. MS, NMR, IR, elemental analysis, ... ? ")
  }
  #
  ## each radical possesses the following list structure
  ## Rad01 <- list(
  ##   g.iso = 2.00232,
  ##   nuclear.system,
  ##   natur.abund = TRUE,
  ##   lineG.content = 1,
  ##   lineGL.DeltaB = list(1,NULL),
  ##   Intensity.sim.factor = 1
  ## )
  #
  ## assign radical names for the entire `radicals.system`,
  ## even though this is required for the radical
  ## notation/names later, it might be also helpful for later
  ## debugging or extracting specific values
  names(radicals.system) <-
    sapply(
      1:length(radicals.system),
      function(i) { paste0("Radical_",LETTERS[i]) }
    )
  #
  ## collect all g-values into vector
  g.iso.vec <-
    sapply(radicals.system, function(radical) radical$g.iso)
  #
  ## collect all `nuclear.system` into one list
  nuclear.system.list <-
    lapply(
      radicals.system, function(radical) {
        radical$nuclear.system
      }
    )
  #
  ## collect all natur. abundances (TRUE or FALSE)
  natur.abund.vec <-
    sapply(
      radicals.system, function(radical) {
        radical$natur.abund
      }
    )
  #
  ## collect all Gaussian contents
  lineG.content.vec <-
    sapply(
      radicals.system, function(radical) {
        radical$lineG.content
      }
    )
  #
  ## collect all linewidths
  lineGL.DeltaB.list <-
    lapply(
      radicals.system, function(radical) {
        radical$lineGL.DeltaB
      }
    )
  #
  ## collect all simulated intensity multiplication factors
  Intensity.sim.factors <-
    sapply(
      radicals.system, function(radical) {
        radical$Intensity.sim.factor
      }
    )
  #
  ## all data frames of simulated spectra
  ## corresponding to each nuclear group in one list:
  df.systems <-
    Map(
      function(o,p,q,r,s)
      {
        eval_sim_EPR_iso(
          g.iso = o,
          instrum.params = instrum.params,
          B.unit = B.unit,
          path_to_dsc_par = path_to_dsc_par,
          origin = origin,
          nuclear.system = p,
          natur.abund = q,
          lineSpecs.form = lineSpecs.form,
          lineGL.DeltaB = r,
          lineG.content = s,
          Intensity.sim = Intensity.sim
        )$df ## data frame from the simulation list
      },
      unname(g.iso.vec),
      unname(nuclear.system.list),
      unname(natur.abund.vec),
      unname(lineGL.DeltaB.list),
      unname(lineG.content.vec)
    )
  #
  ## Multiplication of the individual data frame `Intensity.sim`
  ## by the corresponding component sim.intensity factors
  Intensity.sim.weight.vec <-
    unname(Intensity.sim.factors) /
    sum(unname(Intensity.sim.factors))
  df.systems.weighted <-
    Map(function(u,v)
    {
      df.systems[[u]] <- df.systems[[u]] %>%
        dplyr::mutate(!!quo_name(Intensity.sim) :=
                        v * .data[[Intensity.sim]])
    },
    seq(df.systems),
    Intensity.sim.weight.vec
    )
  #
  ##  -------------  LONG-TABLE FORMAT FOR OVERLAY SPECTRA ----------------
  #
  ## `df.systems.weight` into long table format
  character.component.vec <- names(radicals.system)
  df.systems.weighted.long <-
    dplyr::bind_rows(
      df.systems.weighted,
      .id = "Sim_Components"
    )
  ## convert character numbers into alphabet characters
  ## defined by `character.component.vec`:
  df.systems.weighted.long$Sim_Components <-
    factor(
      df.systems.weighted.long$Sim_Components,
      labels = character.component.vec
    )
  #
  ##  ---------------------  Integration ---------------------------------
  #
  df.systems.weighted.integ.long <-
    df.systems.weighted.long %>%
    dplyr::group_by(.data$Sim_Components) %>%
    dplyr::mutate(
      Sim_sigmoid_Integs =
        eval_integ_EPR_Spec(
          dplyr::pick(dplyr::all_of(c(paste0("Bsim_",B.unit),
                                      Intensity.sim))),
          B = paste0("Bsim_",B.unit),
          B.unit = B.unit,
          Intensity = Intensity.sim,
          lineSpecs.form = lineSpecs.form,
          sigmoid.integ = TRUE,
          vectorize = TRUE
        )$sigmoid ## take the sigmoid integral for later evaluation
    )
  #
  ##  ------------------------ Areas ---------------------------------------
  #
  df.systems.areas <-
    df.systems.weighted.integ.long %>%
    dplyr::group_by(.data$Sim_Components) %>%
    dplyr::summarize(Sim_areas = max(.data$Sim_sigmoid_Integs))
  #
  ## WIDE-TABLE FORMAT FOR THE SIM. EPR SPECTRAL SUM
  ## rowwise by `rowSums`
  #
  df.systems.weighted.wide <-
    df.systems.weighted.long %>%
    pivot_wider(
      names_from = dplyr::all_of(c("Sim_Components")),
      values_from = dplyr::all_of(c(Intensity.sim))
    ) %>%
    dplyr::mutate(
      !!quo_name(paste0(Intensity.sim,"_Sum")) :=
        rowSums(
          dplyr::across(dplyr::matches("^Rad.*[[:upper:]]$"))
        )
    )
  #
  ## ------------------- Overall Integration ------------------------------
  #
  df.systems.weighted.wide$Sim_sigmoid_Integ <-
    eval_integ_EPR_Spec(
      df.systems.weighted.wide,
      B = paste0("Bsim_",B.unit),
      B.unit = B.unit,
      Intensity = paste0(Intensity.sim,"_Sum"),
      lineSpecs.form = lineSpecs.form,
      sigmoid.integ = TRUE,
      vectorize = TRUE
    )$sigmoid
  ## delete/-select columns A,B,C,...etc
  df.systems.weighted.wide <-
    df.systems.weighted.wide %>%
    dplyr::select(
      dplyr::all_of(
        c("Bsim_mT",
          "Bsim_G",
          "Sim_sigmoid_Integ",
          paste0(Intensity.sim,"_Sum"))
      )
    )
  #
  ##  -------------------- Overall Sum --------------------------------------
  #
  systems.area <-
    max(df.systems.weighted.wide$Sim_sigmoid_Integ)
  #
  ##  ----------- new weighted sum column in `df.systems.areas` -------------
  #
  df.systems.areas <-
    df.systems.areas %>%
    dplyr::mutate(
      weighted_Sim_areas = .data$Sim_areas / systems.area
    )
  #
  ## ------------------- SUMMARIZING ALL THE RESULTS --------------------
  ## ----------- (AT THE END IT WILL BE LIST OF DFs and PLOTS) -------------
  #
  ## overlay plot from the long table format
  ## y-axis label depending on derivative or integrated line form
  if (grepl("deriv|Deriv",lineSpecs.form)){
    ylab <-
      bquote(
        d * italic(I)[EPR] ~ "/" ~ d * italic(B) ~ ~"(" ~ p.d.u. ~ ")"
      )
  }
  if (grepl("integ|Integ|absorpt|Absorpt",lineSpecs.form)){
    ylab <- bquote(italic(Intensity) ~ ~"(" ~ p.d.u. ~ ")")
  }
  #
  plot.sim.comps.overlay <-
    ggplot(data = df.systems.weighted.long,
           aes(x = .data[[paste0("Bsim_",B.unit)]],
               y = .data[[Intensity.sim]],
               color = .data$Sim_Components)) +
    geom_line(linewidth = 0.75) +
    labs(color = "Simulation\nComponents",
         x = bquote(italic(B) ~ "(" ~ .(B.unit) ~ ")"),
         y = ylab) +
    plot_theme_NoY_ticks() +
    theme(legend.title = element_text(size = 14),
          legend.text = element_text(size = 13))
  #
  ## the above corresponding data frame (incl. integrals/areas)
  # `df.systems.weighted.integ.long`
  #
  ## data frame with component areas/integrals
  # see `df.systems.areas`
  #
  ## the overall/sum plot
  plot.sim.sum <-
    ggplot(data = df.systems.weighted.wide) +
    geom_line(aes(x = .data[[paste0("Bsim_",B.unit)]],
                  y = .data[[paste0(Intensity.sim,"_Sum")]]),
              linewidth = 0.75,
              color = "blue") +
    labs(x = bquote(italic(B) ~ "(" ~ .(B.unit) ~ ")"),
         y = ylab) +
    plot_theme_NoY_ticks()
  #
  ## list of the all results and/or plots
  if (is.null(plot.sim.interact)) {
    result.sim <- list(
      df = df.systems.weighted.integ.long,
      df.areas = df.systems.areas,
      df.sum = df.systems.weighted.wide,
      plot.components = plot.sim.comps.overlay,
      plot.sum = plot.sim.sum
    )
  } else {
    if (plot.sim.interact == "components") {
      result.sim <- plot_EPR_Specs2D_interact(
        data.spectra = df.systems.weighted.long,
        x = paste0("Bsim_", B.unit),
        x.unit = B.unit,
        Intensity = Intensity.sim,
        var2nd.series = "Sim_Components",
        lineSpecs.form = lineSpecs.form,
        legend.title = "Sim. Components",
        legend.title.size = 14
      )
    }
    if (plot.sim.interact == "sum") {
      result.sim <- plot_EPR_Specs2D_interact(
        data.spectra = df.systems.weighted.wide,
        x = paste0("Bsim_", B.unit),
        x.unit = B.unit,
        Intensity = paste0(Intensity.sim, "_Sum"),
        lineSpecs.form = lineSpecs.form
      )
    }
  }
  return(result.sim)
}
