#'
#' Least-Squares Fitting of Isotropic EPR Spectra by Simulations
#'
#'
#' @family Simulations and Optimization
#'
#'
#' @description
#'   Least-squares (OLS or WLS) fitting of the simulated spectrum onto the experimental one represents an important
#'   step in the analysis of EPR spectra. Parameters of the simulated spectrum like \eqn{g_{\text{iso}}};
#'   coupling constants (in \code{MHz}) \eqn{A_{\text{iso}}} for each group of equivalent nuclei; linewidth
#'   (either \eqn{\Delta B_{\text{pp}}} or \eqn{FWHM} depending on the \code{lineSpecs.form} argument);
#'   spectral baseline (see the \code{baseline.correct} argument) and finally the intensity (multiplication coefficient)
#'   are optimized by methods listed in the \code{\link{optim_for_EPR_fitness}}.
#'   The \code{lineG.content} corresponding parameter is the only one,
#'   which needs to be varied "manually". For an extended version of this function
#'   (including automatic \code{lineG.content} variations), please refer to the \code{\link{eval_sim_EPR_isoFit_space}}.
#'   A more visual form of the actual function is represented by the \code{\link{eval_sim_EPR_isoFitb}}.
#'
#'
#' @note
#'   In order to guess suitable intensity multiplication constant (please, refer to the \code{optim.params.init}
#'   argument), one might compare the intensities of the experimental (\code{expr}) and simulated (\code{sim})
#'   EPR spectrum by one of the interactive or static plot functions (e.g. \code{\link{plot_EPR_Specs}}
#'   or \code{\link{plot_EPR_Specs2D_interact}}) as well as by the \code{\link{eval_sim_EPR_iso}}. Accordingly,
#'   \strong{the initial intensity multiplication constant} can be estimated as the ratio
#'   \strong{max(\code{expr} intensity)/max(\code{sim} intensity) * 0.25}. The coefficient \code{0.25(1/4)} is
#'   selected in order to be sure that both of the experimental and initially simulated EPR spectra,
#'   in the graphical output (see the \code{Value}), are clearly visible if \code{check.fit.plot = TRUE}.
#'   Otherwise, the spectra may overlay and it will be difficult to differentiate between them. Of course,
#'   any intensity multiplication coefficient, close to the experimental EPR intensity, can be applied as a starting
#'   point to evaluate the fit.
#'
#'   To fix one or more simulation parameter(s) (i.e. parameter(s) which is/are not optimized) during
#'   the fitting procedure, the corresponding \code{optim.parms.lower} as well as the \code{optim.params.upper} vector
#'   element(s) must equal to that of the \code{optim.params.init}. Please, refer to the \code{Examples} below
#'   for the simulation fit of aminoxyl radical EPR spectrum with bound constraints and fixed A(1 x 14N).
#'   An alternative selection of a non-optimized/fixed simulation parameter can be also done by using
#'   the \code{optim.params.fix.id} argument, which can be also applied to fix the simulation parameters when searching
#'   for the best fit by the \code{\link{eval_sim_EPR_isoFit_space}}. Therefore, the \code{optim.params.fix.id} argument
#'   just selects an element of the \code{optim.params.init} (by its corresponding index) and accordingly,
#'   the selected simulation parameter value won't be optimized.
#'
#'   A simple EPR spectrum analysis by interactive simulation using the \code{\link{plot_eval_ExpSim_app}}
#'   may return an \code{.R} script/code snippet for the \strong{initial} simulation \strong{fit} and therefore
#'   the user does not have to write (or remember) the entire code required to run the \code{eval_sim_EPR_isoFit}.
#'   Rather, she/he can instantly and seamlessly analyze an isotropic EPR spectrum by optimizing the simulation parameters,
#'   right after saving and then subsequently running of the above-mentioned script.
#'
#'
#'
#' @inheritParams eval_gFactor_Spec
#' @param Blim Numeric vector, magnetic flux density in \code{mT}/\code{G}
#'   corresponding to lower and upper \strong{visual limit} of the selected \eqn{B}-region,
#'   such as \code{Blim = c(3495.4,3595.4)}. \strong{Default}: \code{Blim = NULL} (corresponding to the entire
#'   \eqn{B}-range of EPR spectrum). \strong{This does not correspond to simulation fit data region !}.
#'   If narrower \eqn{B}-region (in comparison to the original one) is required to fit the EPR spectrum,
#'   the filtering has to be done prior to own fitting procedure. For example, if the original data frame
#'   (\code{df.spectr.orgin} within 200 G), of the experimental EPR spectrum, should be fitted within
#'   the region of \code{B = c(3450,3550)} (100 G), following operation must be performed:
#'   \code{df.spectr.actuall <- df.spectr.origin |> dplyr::filter(dplyr::between(B_G,3450,3550))},
#'   where the \code{df.spectr.actuall} serves as an input (represented by the \code{data.spectr.expr}
#'   argument) for the function.
#' @param data.spectr.expr Data frame object/table, containing the experimental spectral data with the magnetic flux density
#'   (\code{"B_mT"} or \code{"B_G"}) and the intensity (see the \code{Intensity.expr} argument) columns.
#' @param Intensity.expr Character string, pointing to column name of the experimental EPR intensity within
#'   the original \code{data.spectr.expr}. \strong{Default}: \code{dIepr_over_dB}.
#' @param Intensity.sim Character string, pointing to column name of the simulated EPR intensity within the related output
#'   data frame. \strong{Default}: \code{Intensity.sim = "dIeprSim_over_dB"}.
#' @param nuclear.system.noA List or nested list \strong{without estimated hyperfine coupling constant values},
#'   such as \code{list("14N",1)} or \code{list(list("14N", 2),list("1H", 4),list("1H", 12))}. The \eqn{A}-values
#'   are already defined as elements of the \code{optim.params.init} argument/vector. If the EPR spectrum
#'   does not display any hyperfine splitting, the argument definition reads \code{nuclear.system.noA = NULL} (\strong{default}).
#' @param baseline.correct Character string, referring to baseline correction of the simulated/fitted spectrum.
#'   Corrections like \code{"constant"} (\strong{default}), \code{"linear"} or \code{"quadratic"} can be applied.
#' @param lineG.content Numeric value between \code{0} and \code{1}, referring to content of the \emph{Gaussian} line form.
#'   If \code{lineG.content = 1} (\strong{default}) it corresponds to "pure" \emph{Gaussian} line form
#'   and if \code{lineG.content = 0} it corresponds to \emph{Lorentzian} one. The value from (0,1)
#'   (e.g. \code{lineG.content = 0.5}) represents the linear combination (for the example above,
#'   with the coefficients 0.5 and 0.5) of both line forms => so called \emph{pseudo-Voigt}.
#' @param lineSpecs.form Character string, describing either \code{"derivative"} (\strong{default})
#'   or \code{"integrated"} (i.e. \code{"absorption"} which can be used as well) line form
#'   of the analyzed EPR spectrum/data.
#' @param optim.method Character string (vector), setting the optimization method(s) gathered within
#'   the \code{\link{optim_for_EPR_fitness}}. \strong{Default}: \code{optim.method = "neldermead"}. Additionally,
#'   several consecutive methods can be defined like \code{optim.method = c("levenmarq","neldermead")}, where
#'   the best fit parameters from the previous method are used as input for the next one. In such case, the output
#'   is \code{list} with the elements/vectors from each method, in order to see the progress of the optimization.
#' @param optim.params.init Numeric vector with the initial parameter guess (elements) where the \strong{first five
#'   elements are immutable}
#'   \enumerate{
#'   \item g-value (g-factor)
#'
#'   \item \strong{G}aussian linewidth
#'
#'   \item \strong{L}orentzian linewidth
#'
#'   \item baseline constant (intercept or offset)
#'
#'   \item intensity multiplication constant
#'
#'   \item baseline slope (only if \code{baseline.correct = "linear"} or \code{baseline.correct = "quadratic"}),
#'   if \code{baseline.correct = "constant"} it corresponds to the \strong{first HFCC} (\eqn{A_1})
#'
#'   \item baseline quadratic coefficient (only if \code{baseline.correct = "quadratic"}),
#'   if \code{baseline.correct = "constant"} it corresponds to the \strong{second HFCC} (\eqn{A_2}),
#'   if \code{baseline.correct = "linear"} it corresponds to the \strong{first HFCC} (\eqn{A_1})
#'
#'   \item additional HFCC (\eqn{A_3}) if \code{baseline.correct = "constant"} or if
#'   \code{baseline.correct = "linear"} (\eqn{A_2}), if \code{baseline.correct = "quadratic"} it corresponds
#'   to the \strong{first HFCC} (\eqn{A_1})
#'
#'   \item ...additional HFCCs (\eqn{A_k...}, each vector element is reserved only for one \eqn{A})
#'   }
#'   DO NOT PUT ANY OF THESE PARAMETERS to \code{NULL}. If the lineshape is expected to be pure
#'   \strong{L}orentzian or pure \strong{G}aussian then put the corresponding vector element to \code{0}.
#' @param optim.params.fix.id Numeric value/vector of index/indices of the \code{optim.params.init}, corresponding
#'   to optimization/simulation parameter(s) to be fixed. For example, if the g-Value and the (intensity) multiplication
#'   constant should not be optimized (their values should be fixed during the procedure), the argument must be defined
#'   as follows: \code{optim.params.fix.id = c(1,5)} (see also the \code{optim.params.init} description
#'   for the simulation/optimized parameters order). \strong{Default}: \code{optim.params.fix.id = NULL}, indicating
#'   that none of the \code{optim.params.init} is fixed, i.e. all parameters are optimized within their default/defined
#'   boundaries (see the \code{optim.params.lower} and the \code{optim.params.upper}). Alternatively, the parameter value(s)
#'   can be also adjusted by assigning the \code{optim.params.init} + \code{optim.params.lower} + \code{optim.params.upper}
#'   elements to the same value.
#' @param optim.params.lower Numeric vector (with the same element order like \code{optim.params.init})
#'   with the lower bound constraints. \strong{Default}: \code{optim.params.lower = NULL} which actually
#'   equals to \eqn{g_{\text{init}} - 0.001}, \eqn{0.8\,\Delta B_{\text{G,init}}},
#'   \eqn{0.8\,\Delta B_{\text{L,init}}}, baseline intercept initial constant \eqn{- 0.001},
#'   intensity multiplication initial constant \eqn{= 0.75\,\text{init}}, baseline initial slope \eqn{- 5} (in case
#'   the \code{baseline.correct} is set either to \code{"linear"} or \code{"quadratic"}) and finally,
#'   the baseline initial quadratic coefficient \eqn{- 5} (in case the \code{baseline.correct} is set to
#'   \code{"quadratic"}). Default lower limits of all hyperfine coupling constant (HFCCs) are set to \eqn{0.875\,A_{\text{init}}}.
#' @param optim.params.upper Numeric vector (with the same element order like \code{optim.params.init})
#'   with the upper bound constraints. \strong{Default}: \code{optim.params.upper = NULL} which actually
#'   equals to \eqn{g_{\text{init}} + 0.001}, \eqn{1.2\,\Delta B_{\text{G,init}}},
#'   \eqn{1.2\,\Delta B_{\text{L,init}}}, baseline intercept initial constant \eqn{+ 0.001},
#'   intensity multiplication initial constant \eqn{= 1.25\,\text{init}}, baseline initial slope \eqn{+ 5} (in case
#'   the \code{baseline.correct} is set either to \code{"linear"} or \code{"quadratic"}) and finally,
#'   the baseline initial quadratic coefficient \eqn{+ 5} (in case the \code{baseline.correct} is set to
#'   \code{"quadratic"}). Default upper limits of all HFCCs are set to \eqn{1.125\,A_{\text{init}}}.
#' @param Nmax.evals Numeric value, maximum number of function evaluations and/or iterations.
#'   The only one method, limited by this argument, is \code{\link[minpack.lm]{nls.lm}}, where
#'   \code{Nmax.evals = 1024}. Higher \code{Nmax.evals} may extremely extend the optimization
#'   time, therefore the \strong{default} value reads \code{Nmax.evals = 512}. However, the \code{"pswarm"}
#'   method requires at least the default or even higher values.
#' @param fit.weights Numeric vector, weights for the simulation fit. \strong{Default}: \code{fit.weights = NULL}.
#'   (corresponding to weights of \code{1}). Their general form can be expressed by the \eqn{1 / variance}
#'   for all of the observations/points. If the variance is not known, the vector can be estimated from
#'   the linear regression of the auxiliary residual plot (i.e. `lin.fit <- lm(abs(residuals) ~ fitted)`,
#'   also refer to the \code{\link{plot_eval_RA_forFit}}), and by the evaluation
#'   of `1 / fitted(lin.fit)^2` from that auxiliary relation. Finally, use those weights for the simulation
#'   fit again. Such procedure can be repeated several times (in a loop) until the fitting parameters do not change.
#'   The argument is ONLY ACTIVATED IF the residual analysis between the experimental data
#'   and the simulation fit exhibits heteroscedasticity.
#' @param check.fit.plot Logical, whether to return overlay plot with the initial simulation + the best simulation
#'   fit + experimental spectrum (including residuals in the lower part of the plot,
#'   \code{check.fit.plot = TRUE}, \strong{default}) or with the following three spectra
#'   (\code{check.fit.plot = FALSE}): 1. experimental, 2. the best simulated one with the baseline fit
#'   and 3. the best simulated spectrum with the baseline fit subtracted. The latter two are offset for clarity,
#'   within the plot.
#' @param msg.optim.progress Logical, whether to display message (in the R console) about progress of the \code{optim.method}
#'   during the optimization/fitting procedure, e.g.
#'   \code{"EPR simulation parameters are currently being optimized by NELDERMEAD, method 1 of 2..."} and at the end
#'   it shows the elapsed time. \strong{Default}: \code{msg.optim.progress = TRUE}. If \code{FALSE}, no message
#'   is displayed. Latter option is especially suitable for the case when \code{output.list.forFitSp = TRUE} (see below).
#'   This argument can be combined with the optional \code{eval.optim.progress} (see below or described in the
#'   \code{\link{optim_for_EPR_fitness}}).
#' @param output.list.forFitSp Logical. If \code{TRUE}, \code{list} with the following components will be exclusively returned:
#'   1. optimized parameters from the best fit (together with the minimum sum of residual squares)
#'   and 2. Plot of the experimental as well as simulated EPR spectrum depending on \code{check.fit.plot} (see \code{Value}).
#'   Such output is applied for the \code{\link{eval_sim_EPR_isoFit_space}},
#'   therefore, the \strong{default} value reads \code{output.list.final = FALSE}.
#' @param ... additional arguments specified, see also \code{\link{optim_for_EPR_fitness}},
#'   like \code{eval.optim.progress = TRUE} (which is \code{FALSE} by \strong{default}), \code{pswarm.size},
#'   \code{pswarm.diameter}, \code{pswarm.type}, \code{tol.step} + \code{optim.method} depended additional arguments.
#'
#'
#' @return Optimization/Fitting procedure results in vector or data frame or list depending on the \code{check.fit.plot}
#'   and \code{output...} arguments.
#'   \enumerate{
#'   \item If \code{check.fit.plot = TRUE} or \code{check.fit.plot = FALSE}, the result corresponds
#'   to list with the following components:
#'   \describe{
#'   \item{plot}{Visualization of the experimental as well as the best fitted EPR simulated spectra.
#'   If \code{check.fit.plot = TRUE}, the overlay plot consists of the initial simulation + the best simulation
#'   fit + experimental spectrum, including residuals in the plot lower part. Whereas, if \code{check.fit.plot = FALSE},
#'   following three spectra are available: 1. experimental, 2. the best simulated one with the baseline fit
#'   and 3. the best simulated spectrum with the baseline fit subtracted. The latter two are offset for clarity.}
#'   \item{ra}{Simple residual analysis - a list consisting of 4 elements: diagnostic plots
#'   \code{plot.rqq()} function, \code{plot.histDens}; original data frame (\code{df}) with residuals
#'   (+ additional weighted residuals if \code{fit.weights} is not \code{NULL}) and their corresponding
#'   statistical \code{measures} vector. For details, please refer to the \code{\link{plot_eval_RA_forFit}}.
#'   Also run the latter with \code{"Weighted_Residuals"} if \code{fit.weights} is not \code{NULL}.}
#'   \item{best.fit.params}{Vector of the best (final) fitting (optimized) parameters, for each corresponding
#'   \code{optim.method}, to simulate the experimental EPR spectrum, see also description of the \code{optim.params.init}.}
#'   \item{best.fit.par.names}{Character string vector corresponding to names of the \code{best.fit.params}.}
#'   \item{nuclear.system}{List consisting of all considered nuclei, and their optimized (best fitted) coupling
#'   constants \eqn{A} in MHz, which may be used for additional EPR simulation (see the \code{\link{eval_sim_EPR_iso}}).}
#'   \item{spec.expr.params}{Named numeric vector of parameters to record the experimental EPR spectrum,
#'   equal to \code{instrum.params} argument from the \code{\link{eval_sim_EPR_iso}}.
#'   To be used for additional simulations.}
#'   \item{df}{Tidy data frame (table) with the magnetic flux density and intensities of the experimental,
#'   the best simulated/fitted, as well as the initially simulated EPR spectrum and residuals
#'   (if \code{check.fit.plot = TRUE}), or wide data frame with the following variables / columns
#'   (for \code{check.fit.plot = FALSE}): magnetic flux density, intensity of the experimental
#'   spectrum, intensity of the best simulated one (including the baseline fit), residual intensity and finally,
#'   the best simulated spectrum intensity without the baseline fit.}
#'   \item{min.rss}{Minimum sum of residual squares (vector) after the least-square procedure.}
#'   \item{cov.df}{Covariance \code{matrix} of a data frame, consisting of EPR experimental, simulated (best fit) and the residual
#'   intensities as columns/variables. Covariance between the experiment and simulation should be positive and strong
#'   for a decent fit. Contrary, the \code{cov} between the simulation and residuals should be ideally close to \code{0},
#'   indicating no systematic relationship. However, the covariance is scale-depended and must be "normalized". Therefore,
#'   for such a purpose, the correlation is defined as shown below.}
#'   \item{cor.df}{Function to evaluate correlation \code{matrix} of a data frame, consisting of EPR experimental,
#'   simulated (best fit) and residual intensities as columns/variables. Such matrix can be additionally nicely visualized
#'   by a correlation \code{plot} created by the \code{\link[corrplot]{corrplot}} function.
#'   A higher positive correlation (between the experiment
#'   and the best fit), with the value close to \code{1}, indicates that simulation best fit nicely follows
#'   the experimental spectrum. Contrary, no clear correlation between the residuals and the experimental/fitted
#'   EPR intensities must be visible. Therefore, such correlation should be ideally close to \code{0}.
#'   Three \code{methods} are available: \code{"pearson"} (\strong{default}), \code{"spearman"} (captures monotonic relationships)
#'   and \code{"kendall"} (for small data ensembles), see also \code{\link[stats]{cor}}. A non-"pearson" method is suitable for data/residuals
#'   which are hardly described by the normal/Gaussian distribution. However, even in such case,
#'   the "Pearson" corr. coefficient can still serve as a descriptive similarity measure to compare the experimental
#'   and fitted spectral shapes. In order to figure out whether the spectral intensities of the experimental spectrum
#'   can be reproduced by the simulation fit, one can also use the concordance correlation (see \code{\link{eval_CCC_forFit}}).}
#'   \item{abic}{Final (refer to the \code{optim.method} argument) list, consisting of Akaike and Bayesian
#'   information criteria (AIC & BIC) vector (\code{abic.vec})
#'   and \code{message}, denoting the residuals/errors distribution, applied to evaluate
#'   those criteria. To be used while comparing different simulation fits. The lower the (negative) values,
#'   the better the fit. Please, refer to the \code{\link{eval_ABIC_forFit}}.}
#'   \item{N.evals}{Number of iterations/function evaluations completed before termination.
#'   If the \code{pswarm} optimization algorithm is included in \code{optim.method}, the \code{N.evals}
#'   equals to vector with the following elements: number of function evaluations, number of iterations (per one particle)
#'   and the number of restarts.}
#'   \item{N.converg}{Vector or simple integer code indicating the successful completion
#'   of the optimization/fit. In the case of \code{"levenmarq"} method, the vector elements coincide with
#'   the sum of residual squares at each iteration. If the \code{optim.method = "pswarm"} is applied, one of the following
#'   codes can be returned: \code{0}: algorithm terminated by reaching the absolute tolerance,
#'   \code{1}: maximum number of function evaluations reached, \code{2}: maximum number of iterations reached,
#'   \code{3}: maximum number of restarts reached, \code{4}: maximum number of iterations without improvement reached.
#'   For all the other remaining methods (coming from \code{{nloptr}} package), the integers have to be positive
#'   to indicate successful convergence.}
#'   }
#'
#'   \item If \code{output.list.forFitSp = TRUE}, the function exclusively returns list with the two components,
#'   which is to be applied for the \code{\link{eval_sim_EPR_isoFit_space}} or similar functions.
#'   \describe{
#'   \item{params}{A vector, containing the following elements:
#'   \enumerate{
#'   \item The best fitting (optimized) parameters (related to the \code{optim.params.init} argument).
#'
#'   \item Minimum sum of residual squares (corresponding to previous item).
#'
#'   \item \strong{S}tandard \strong{d}eviation (SD) of residuals, after the (final) \code{optim.method} procedure.
#'
#'   \item \strong{M}edian \strong{a}bsolute \strong{d}eviation (MAD) after the (final) \code{optim.method} procedure.
#'
#'   \item Akaike Information Criterion/AIC metric (refer to \code{\link{eval_ABIC_forFit}}),
#'   after the (final) \code{optim.method}.
#'
#'   \item Bayesian Information Criterion/BIC metric (refer to \code{\link{eval_ABIC_forFit}}),
#'   after the (final) \code{optim.method}.
#'   }}
#'   \item{plot}{Visualization of the experimental as well as the best fitted EPR simulated spectra depending
#'   on the \code{check.fit.plot}. It corresponds either to EPR spectra with residuals or to those with baseline correction,
#'   (please, refer to the \code{check.fit.plot} argument description).}
#'   }
#'   }
#'
#'
#' @examples
#' ## loading built-in example dataset which is simple
#' ## EPR spectrum of the aminoxyl radical:
#' aminoxyl.data.path <-
#'   load_data_example(file = "Aminoxyl_radical_a.DTA")
#' aminoxyl.data <-
#'   readEPR_Exp_Specs(
#'     path_to_file = aminoxyl.data.path,
#'     qValue = 2100
#'  )
#' #
#' ## EPR spectrum simulation fit with "Nelder-Mead"
#' ## optimization method with `check.fit.plot = FALSE`:
#' tempo.test.sim.fit.a <-
#'   eval_sim_EPR_isoFit(data.spectr.expr = aminoxyl.data,
#'     nu.GHz = 9.806769,
#'     lineG.content = 0.75,
#'     optim.method = "neldermead",
#'     nuclear.system.noA = list("14N",1),
#'     baseline.correct = "linear",
#'     optim.params.init =
#'       c(2.0056, # g-value
#'         4.8, # G Delta Bpp
#'         4.8, # L Delta Bpp
#'         0, # intercept (constant) lin. baseline
#'         0.018, # Sim. intensity multiply
#'         1e-6, # slope lin. baseline
#'         51), # A in MHz
#'     check.fit.plot = FALSE,
#'     msg.optim.progress = FALSE
#'   )
#' ## OUTPUTS:
#' ## best fit parameters and their names:
#' tempo.test.sim.fit.a$best.fit.params
#' tempo.test.sim.fit.a$best.fit.par.names
#' #
#' ## spectrum plot with experimental spectrum,
#' ## simulated one with the linear baseline fit
#' ## and simulated one with the linear baseline
#' ## fit subtracted:
#' tempo.test.sim.fit.a$plot
#' #
#' ## minimum sum of residual squares:
#' tempo.test.sim.fit.a$min.rss
#' #
#' ## number of evaluations / iterations:
#' tempo.test.sim.fit.a$N.evals
#' #
#' ## convergence, in this case it is represented
#' ## by the integer code indicating the successful
#' ## completion (it must be > 0):
#' tempo.test.sim.fit.a$N.converg
#' #
#' ## preview of data frame including all EPR spectra:
#' head(tempo.test.sim.fit.a$df)
#' #
#' ## present both (best) simulated as well as experimental
#' ## epr spectra together by the `present_EPR_Sim_Spec()`,
#' ## using the same data frame
#' present_EPR_Sim_Spec(
#'   data.spectr.expr = tempo.test.sim.fit.a$df,
#'   data.spectr.sim = tempo.test.sim.fit.a$df,
#'   Intensity.expr = "Experiment",
#'   Intensity.sim = "Simulation",
#'   Intensity.shift.ratio = NULL
#' ) + plot_theme_NoY_ticks(legend.text =
#'       ggplot2::element_text(size = 13)
#'    )
#' #
#' ## similar EPR spectrum simulation fit with "particle swarm"
#' ## optimization algorithm and `check.fit.plot = TRUE` option
#' ## as well as user defined bound constraints, including
#' ## fixed A(1 x 14N) = 52.68 MHz:
#' tempo.test.sim.fit.b <-
#'   eval_sim_EPR_isoFit(data.spectr.expr = aminoxyl.data,
#'     nu.GHz = 9.806769,
#'     lineG.content = 0.75,
#'     optim.method = "pswarm",
#'     nuclear.system.noA = list("14N",1),
#'     baseline.correct = "constant",
#'     optim.params.init = c(2.0062,4.8,4.8,0,8e-3,52.68),
#'     optim.params.lower = c(2.0048,4.6,4.6,-1e-4,5e-3,52.68),
#'     optim.params.upper = c(2.0068,5.0,5.0,1e-4,1.5e-2,52.68),
#'     check.fit.plot = TRUE,
#'     eval.optim.progress = TRUE ## iterations, progress
#'   )
#' ## OUTPUTS:
#' ## minimum sum of residual squares:
#' tempo.test.sim.fit.b$min.rss
#' #
#' ## check and compare the previous value
#' ## by residual analysis (`ra`)
#' sum((tempo.test.sim.fit.b$ra$df$Residuals)^2)
#' #
#' ## number of evaluations / iterations:
#' tempo.test.sim.fit.b$N.evals
#' #
#' ## best fit parameters:
#' tempo.test.sim.fit.b$best.fit.params
#' #
#' ## "Pearson" correlation matrix of the EPR simulation fit:
#' tempo.test.sim.fit.b$cor.df()
#' #
#' ## visualization of the previous matrix:
#' tempo.test.sim.fit.b$cor.df() %>%
#'   corrplot::corrplot(addCoef.col = "#c2c2c2")
#' #
#' ## quick simulation check by plotting the both
#' ## simulated and the experimental EPR spectra
#' ## together with the initial simulation
#' ## and the residuals (differences between the
#' ## experiment and the best fit)
#' tempo.test.sim.fit.b$plot
#' #
#' ## simple residual density plot
#' ## together with characteristic measures for residuals
#' ## (in the named vector form)
#' tempo.test.sim.fit.b$ra$plot.histDens
#' tempo.test.sim.fit.b$ra$measures
#' #
#' ## Akaike and Bayesian Criteria (AIC & BIC)
#' ## + information about the residuals distribution
#' tempo.test.sim.fit.b$abic
#' #
#' ## residual & Q-Q plots for the proposed normal
#' ## distribution of residuals and confidence level 99%
#' ## (default: 95%/0.95)
#' tempo.test.sim.fit.b$ra$plot.rqq(confidence = 0.99)
#' #
#' ## residual & Q-Q plots for the proposed Student's
#' ## distribution of residuals with degrees of freedom
#' ## df = 2.2 (see the "$message" right above)
#' tempo.test.sim.fit.b$ra$plot.rqq(
#'   residuals.distro = "t",
#'   df = 2.2
#' )
#' #
#' ## fitting of the aminoxyl EPR spectrum
#' ## by the combination of the 1. "Levenberg-Marquardt"
#' ## and 2. "Nelder-Mead" algorithms
#' tempo.test.sim.fit.c <-
#'   eval_sim_EPR_isoFit(aminoxyl.data,
#'                       nu.GHz = 9.86769,
#'                       lineG.content = 0.5,
#'                       optim.method = c("levenmarq",
#'                                        "neldermead"),
#'                       nuclear.system.noA = list("14N",1),
#'                       baseline.correct = "constant",
#'                       optim.params.init = c(2.0060,
#'                                             4.8,
#'                                             4.8,
#'                                             0,
#'                                             7e-3,
#'                                             49),
#'                       check.fit.plot = FALSE
#'                     )
#' ## OUTPUTS:
#' ## best fit parameters for both procedures within a list:
#' tempo.test.sim.fit.c$best.fit.params
#' #
#' ## list - system of interacting nuclei with the best/optimized
#' ## hyperfine couplings in MHz
#' tempo.test.sim.fit.c$nuclear.system
#' #
#' ## compare the results with the example in the `readMAT_params_file`,
#' ## corresponding to the best fit from `Easyspin`
#' #
#' ## `N.converg` also consists of two components
#' ## each corresponding to result of the individual
#' ## optimization method where the "levenmarq" returns
#' ## the sum of squares at each iteration, therefore the 1st
#' ## component is vector and the 2nd one is integer code
#' ## as already stated above:
#' tempo.test.sim.fit.c$N.converg
#' #
#' ## Akaike and Bayesian Criteria (AIC & BIC)
#' ## + information about the residuals distribution
#' tempo.test.sim.fit.c$abic
#'
#'
#'
#' @export
#'
#'
#' @importFrom dplyr rowwise
eval_sim_EPR_isoFit <- function(data.spectr.expr,
                                Intensity.expr = "dIepr_over_dB",
                                Intensity.sim = "dIeprSim_over_dB",
                                nu.GHz,
                                B.unit = "G",
                                Blim = NULL,
                                nuclear.system.noA = NULL, ## no HFCCs, only nucleus and number
                                baseline.correct = "constant", ## "linear" or "quadratic"
                                lineG.content = 0.5,
                                lineSpecs.form = "derivative",
                                optim.method = "neldermead", ## also two consecutive methods as vector
                                optim.params.init,
                                optim.params.fix.id = NULL, ## related to `optim.params.init`
                                optim.params.lower = NULL,
                                optim.params.upper = NULL,
                                Nmax.evals = 512,
                                fit.weights = NULL,
                                check.fit.plot = TRUE,
                                msg.optim.progress = TRUE,
                                output.list.forFitSp = FALSE,
                                ...){
  #
  ## 'Temporary' processing variables
  . <- NULL
  optim.params.length <- NULL
  Residuals <- NULL
  Simulation_NoBasLin <- NULL
  Spectrum <- NULL
  Simulation <- NULL
  #
  ## delete index column if present
  if (any(grepl("index", colnames(data.spectr.expr)))) {
    data.spectr.expr$index <- NULL
  }
  ## if method defined by letter case - upper
  ## convert it automatically into lower
  if (any(grepl("^[[:upper:]]+",optim.method))) {
    optim.method <- tolower(optim.method)
  }
  #
  ## condition for the `nloptr` methods
  optim.nloptr.method.cond <- function(optimize.method){
    if (optimize.method == "slsqp" || optimize.method == "neldermead" ||
        optimize.method == "crs2lm" || optimize.method == "sbplx" ||
        optimize.method == "cobyla" || optimize.method == "lbfgs"){
      #
      return(TRUE)
    } else {
      return(FALSE)
    }
  }
  #
  ## if `baseline.correct` defined by letter case - upper
  ## convert it automatically into lower
  if (grepl("^[[:upper:]]+",baseline.correct)) {
    baseline.correct <- tolower(baseline.correct)
  }
  #
  ## instrumental parameters except the microwave frequency must be read from
  ## the experimental data. It cannot be done by the same way like in simulation
  ## because the relevant instrum. params. like Bsw (B.SW) and Bcf (B.CF) differs
  ## from those presented in `.DSC` and `.par`. The reason is the Teslameter. If it'is
  ## in ON state the measured B values (can be slightly, i.e. usually approx. 1-3 G)
  ## different from those measured by the Hall probe or from the spectrum parameter
  ## settings. If the Teslameter is in ON state the measured values are automatically
  ## written into the text ASCII file. Therefore, to properly compare the simulated
  ## and experimental spectrum these parameters must be extracted form
  ## the original experimental ASCII (`.txt` or `.asc`) data file =>
  B.cf <- stats::median(data.spectr.expr[[paste0("B_",B.unit)]])
  B.sw <- max(data.spectr.expr[[paste0("B_",B.unit)]]) -
    min(data.spectr.expr[[paste0("B_",B.unit)]])
  N.points <- nrow(data.spectr.expr)
  mw.GHz <- nu.GHz
  ## therefore => the named vector
  instrum.params <- c(Bcf = B.cf,Bsw = B.sw,Npoints = N.points,mwGHz = mw.GHz)
  #
  ## Conditions for G-L content and the corresponding linewidth
  if (lineG.content == 1 & optim.params.init[3] != 0){
    stop(" Spectral lineshape is defined as pure Gaussian. Please, put the Lorentzian\n
         linewidth element, corresponding to 3rd `optim.params.int`, to `0` ! ")
  }
  if (lineG.content == 1 & optim.params.init[2] == 0){
    stop(" Spectral lineshape is defined as pure Gaussian. Therefore, the corresponding\n
         linewidth (`optim.params.init[2]`) must be DIFFERENT FROM `0` ! ")
  }
  ## ...the same for Lorentz =>
  if (lineG.content == 0 & optim.params.init[2] != 0){
    stop(" Spectral lineshape is defined as pure Lorentzian. Please, put the Gaussian\n
         linewidth element, corresponding to 2nd `optim.params.int`, to `0` ! ")
  }
  if (lineG.content == 0 & optim.params.init[3] == 0){
    stop(" Spectral lineshape is defined as pure Lorentzian. Therefore,the corresponding\n
         linewidth (`optim.params.init[3]`) must be DIFFERENT FROM `0` ! ")
  }
  ## conditions for parameter guesses (initial parameters)
  if (!is.null(optim.params.lower) & !is.null(optim.params.upper)) {
    if (!is.null(optim.params.fix.id) &
        any((optim.params.upper - optim.params.lower) == 0)) {
      stop(" All three `optim.params.fix.id/lower/upper` cannot be simultaneously defined !!\n
         In order to fix one or more simulation parameters during the optimization/fit,\n
         either use `optim.params.fix.id` or both `optim.params.lower/upper` !! ")
    }
    if ((length(optim.params.init) != length(optim.params.lower)) ||
        (length(optim.params.upper) != length(optim.params.init)) ||
        (length(optim.params.upper) != length(optim.params.lower))) {
      stop("The lengths of `optim.params.init`, `optim.params.lower`,\n
           and `optim.params.upper` are not all equal.\n
           Check the length of all three vectors ! ")
    }
  }
  #
  if (length(optim.params.init) <= length(optim.params.fix.id)){
    stop(" The length of the `optim.params.init` vector is shorter or has the same length \n
         like the `optim.params.fix.id`. If all optimization/simulation parameters are fixed,\n
         the entire fitting procedure cannot be performed, because none \n
         of the `optim.params.init.` are optimized ! ")
  }
  #
  ## Define the length of `nuclear.system.noA` similarly as in simple simulation
  ## check if the list is nested (several groups) or simple (only one group)
  nested_list <- any(sapply(nuclear.system.noA, is.list))
  if (isFALSE(nested_list)){
    ## redefinition of `nuclear.system.noA` list to calculate the spectra without
    ## any additional conditions just by simple =>
    nuclear.system.noA <- list(nuclear.system.noA)
  } else {
    nuclear.system.noA <- nuclear.system.noA
  }
  #
  ## condition to switch among three values
  ## <==> baseline approximation
  baseline.cond.fn <- function(baseline.correct){
    if (baseline.correct == "constant" || baseline.correct == "Constant"){
      return(0)
    } else if (baseline.correct == "linear" || baseline.correct == "Linear"){
      return(1)
    } else if(baseline.correct == "quadratic" || baseline.correct == "Quadratic"){
      return(2)
    }
  }
  #
  # ==================== FUNCTIONS TO PARAMETRIZE SIMULATIONS =====================
  #
  ## ....... by arguments/parameters
  ## based on `optim.method` and the corresponding argument
  ## therefore => AS a FITNESS FUNCTIONS THEY MUST BE DEFINED SEPARATELY !!
  ## for `par` as well as for `x0` OTHERWISE THE OPTIMIZATION WON'T WORK
  ## ----------------- function with `par` -----------------
  fit_sim_params_par <- function(data,
                                 nucs.system,
                                 Intensity.sim,
                                 lineG.content,
                                 baseline,
                                 B.unit,
                                 par){
    #
    ## definition of the 1st param. => g-value
    g.var <- par[1]
    ## definition of the additional params. like line-width
    ## and GL-line content/contribution
    gB.width.var <- par[2]
    lB.width.var <- par[3]
    #
    ## A.vars based on `nucs.system`, such system (definition at the beginning)
    ## must contain only nucleus character string and the corresponding number
    ## of nuclei within the group because As will be varied
    if (is.null(nucs.system)){
      #
      ## function to simulate EPR spectra WITHOUT NUCLEI INTERACTION
      sim_epr_iso_df_noNucs <- function(GL.linewidth,G.line.content) {
        #
        ## `GL.linewidth` is list
        sim.df <-
          eval_sim_EPR_iso(g.iso = g.var,
                           B.unit = B.unit,
                           instrum.params = instrum.params,
                           natur.abund = FALSE,
                           nuclear.system = NULL,
                           lineSpecs.form = lineSpecs.form,
                           lineGL.DeltaB = GL.linewidth,
                           lineG.content = G.line.content,
                           Intensity.sim = Intensity.sim)$df
        #
        return(sim.df)
      }
      #
      if (lineG.content == 0 & gB.width.var == 0) {
        sim.fit.df <-
          sim_epr_iso_df_noNucs(GL.linewidth = list(NULL,lB.width.var),
                                G.line.content = 0
          )
        #
      } else if (lineG.content == 1 & lB.width.var == 0) {
        sim.fit.df <-
          sim_epr_iso_df_noNucs(GL.linewidth = list(gB.width.var,NULL),
                                G.line.content = 1
          )
        #
      } else {
        sim.fit.df <-
          sim_epr_iso_df_noNucs(GL.linewidth = list(gB.width.var,lB.width.var),
                                G.line.content = lineG.content
          )
      }
      #
    } else {
      #
      ## Define the length of `nucs.system` similarly as in simple simulation
      ## check if the list is nested (several groups) or simple (only one group)
      nested_list <- any(sapply(nucs.system, is.list))
      if (isFALSE(nested_list)) {
        ## redefinition of `nucs.system` list to calculate the spectra without
        ## any additional conditions just by simple =>
        nucs.system <- list(nucs.system)
      } else {
        nucs.system <- nucs.system
      }
      ## what is the length of the list (how many nuclear groups)
      nucle_us_i <- sapply(1:length(nucs.system), function(e) nucs.system[[e]][[1]])
      #
      ## adding parameters As to nested list
      ## the first par[1,2,3,4,5,...] is reserved for g,linewidths, baseline and intensity
      ## `A.var` should be explicitly expressed by corresp. x0 elements
      A.var <- switch(3-baseline.cond.fn(baseline.correct = baseline.correct),
                      par[8:(7+length(nucle_us_i))],
                      par[7:(6+length(nucle_us_i))],
                      par[6:(5+length(nucle_us_i))]
      )
      #
      nucs.system.new <- c()
      for (j in seq(nucs.system)) {
        nucs.system.new[[j]] <- c(nucs.system[[j]],A.var[j])
        nucs.system.new[[j]] <- as.list(nucs.system.new[[j]])
      }
      #
      ## function to simulate EPR spectra WITH MUCLEI INTERACTION
      sim_epr_iso_df_Nucs <- function(GL.linewidth,G.line.content){
        #
        ## `GL.linewidth` is list
        sim.df <-
          eval_sim_EPR_iso(g.iso = g.var,
                           B.unit = B.unit,
                           instrum.params = instrum.params,
                           natur.abund = TRUE,
                           nuclear.system = nucs.system.new,
                           lineSpecs.form = lineSpecs.form,
                           lineGL.DeltaB = GL.linewidth,
                           lineG.content = G.line.content,
                           Intensity.sim = Intensity.sim)$df
        #
        return(sim.df)
      }
      #
      ## evaluating simulated intensity like before (in the case of `nucs.system = NULL`)
      if (lineG.content == 0 & gB.width.var == 0) {
        #
        sim.fit.df <-
          sim_epr_iso_df_Nucs(GL.linewidth = list(NULL,lB.width.var),
                              G.line.content = 0
          )
        #
      } else if (lineG.content == 1 & lB.width.var == 0) {
        sim.fit.df <-
          sim_epr_iso_df_Nucs(GL.linewidth = list(gB.width.var,NULL),
                              G.line.content = 1
          )
        #
      } else {
        sim.fit.df <-
          sim_epr_iso_df_Nucs(GL.linewidth = list(gB.width.var,lB.width.var),
                              G.line.content = lineG.content
          )
      }
      #
    }
    if (baseline == "constant" || baseline == "Constant") {
      ## Intensity = a + b*Intensity
      data[[Intensity.sim]] <- par[4] + (par[5] * sim.fit.df[[Intensity.sim]])
    }
    if (baseline == "linear" || baseline == "Linear") {
      ## Intensity = a + b*Intensity + c*B (B = "magnetic flux density")
      data[[Intensity.sim]] <- par[4] + (par[5] * sim.fit.df[[Intensity.sim]]) +
        (par[6] * sim.fit.df[[paste0("Bsim_",B.unit)]])
    }
    if (baseline == "quadratic" || baseline == "Quadratic") {
      ## Intensity = a + b*Intensity + c*B + d*B^2
      data[[Intensity.sim]] <- par[4] + (par[5] * sim.fit.df[[Intensity.sim]]) +
        (par[6] * sim.fit.df[[paste0("Bsim_",B.unit)]]) +
        (par[7] * (sim.fit.df[[paste0("Bsim_",B.unit)]])^2)
    }
    #
    return(data[[Intensity.sim]])
    #
  }
  #
  ## --------- the second function with `x0` -----------------
  fit_sim_params_x0 <- function(data,
                                nucs.system,
                                Intensity.sim,
                                lineG.content,
                                baseline,
                                B.unit,
                                x0){
    #
    ## definition of the 1st param. => g-value
    g.var <- x0[1]
    ## definition of the additional params. like line-width
    ## and GL-line content/contribution
    gB.width.var <- x0[2]
    lB.width.var <- x0[3]
    #
    ## A.vars based on `nucs.system`, such system (definition at the beginning)
    ## must contain only nucleus character string and the corresponding number
    ## of nuclei within the group because As will be varied
    if (is.null(nucs.system)){
      #
      ## function to simulate EPR spectra WITHOUT NUCLEI INTERACTION
      sim_epr_iso_df_noNucs <- function(GL.linewidth,G.line.content){
        #
        ## `GL.linewidth` is list
        sim.df <-
          eval_sim_EPR_iso(g.iso = g.var,
                           B.unit = B.unit,
                           instrum.params = instrum.params,
                           natur.abund = FALSE,
                           nuclear.system = NULL,
                           lineSpecs.form = lineSpecs.form,
                           lineGL.DeltaB = GL.linewidth,
                           lineG.content = G.line.content,
                           Intensity.sim = Intensity.sim)$df
        #
        return(sim.df)
      }
      #
      if (lineG.content == 0 & gB.width.var == 0) {
        sim.fit.df <-
          sim_epr_iso_df_noNucs(GL.linewidth = list(NULL,lB.width.var),
                                G.line.content = 0
          )
        #
      } else if (lineG.content == 1 & lB.width.var == 0) {
        sim.fit.df <-
          sim_epr_iso_df_noNucs(GL.linewidth = list(gB.width.var,NULL),
                                G.line.content = 1
          )
        #
      } else {
        sim.fit.df <-
          sim_epr_iso_df_noNucs(GL.linewidth = list(gB.width.var,lB.width.var),
                                G.line.content = lineG.content
          )
      }
      #
    } else {
      #
      ## Define the length of `nucs.system` similarly as in simple simulation
      ## check if the list is nested (several groups) or simple (only one group)
      nested_list <- any(sapply(nucs.system, is.list))
      if (isFALSE(nested_list)) {
        ## redefinition of `nucs.system` list to calculate the spectra without
        ## any additional conditions just by simple =>
        nucs.system <- list(nucs.system)
      } else {
        nucs.system <- nucs.system
      }
      ## what is the length of the list (how many nuclear groups)
      nucle_us_i <- sapply(1:length(nucs.system), function(e) nucs.system[[e]][[1]])
      #
      ## adding parameters As to nested list
      ## the first par[1,2,3,4,5,...] is reserved for g,linewidths, baseline and intensity
      ## `A.var` should be explicitly expressed by corresp. x0 elements
      A.var <- switch(3-baseline.cond.fn(baseline.correct = baseline.correct),
                      x0[8:(7+length(nucle_us_i))],
                      x0[7:(6+length(nucle_us_i))],
                      x0[6:(5+length(nucle_us_i))]
      )
      #
      nucs.system.new <- c()
      for (j in seq(nucs.system)) {
        nucs.system.new[[j]] <- c(nucs.system[[j]],A.var[j])
        nucs.system.new[[j]] <- as.list(nucs.system.new[[j]])
      }
      #
      ## function to simulate EPR spectra WITH MUCLEI INTERACTION
      sim_epr_iso_df_Nucs <- function(GL.linewidth,G.line.content) {
        #
        ## `GL.linewidth` is list
        sim.df <-
          eval_sim_EPR_iso(g.iso = g.var,
                           B.unit = B.unit,
                           instrum.params = instrum.params,
                           natur.abund = TRUE,
                           nuclear.system = nucs.system.new,
                           lineSpecs.form = lineSpecs.form,
                           lineGL.DeltaB = GL.linewidth,
                           lineG.content = G.line.content,
                           Intensity.sim = Intensity.sim)$df
        #
        return(sim.df)
      }
      #
      ## evaluating simulated intensity like before (in the case of `nucs.system = NULL`)
      if (lineG.content == 0 & gB.width.var == 0) {
        #
        sim.fit.df <-
          sim_epr_iso_df_Nucs(GL.linewidth = list(NULL,lB.width.var),
                              G.line.content = 0
          )
        #
      } else if (lineG.content == 1 & lB.width.var == 0) {
        sim.fit.df <-
          sim_epr_iso_df_Nucs(GL.linewidth = list(gB.width.var,NULL),
                              G.line.content = 1
          )
        #
      } else {
        sim.fit.df <-
          sim_epr_iso_df_Nucs(GL.linewidth = list(gB.width.var,lB.width.var),
                              G.line.content = lineG.content
          )
      }
      #
    }
    if (baseline == "constant" || baseline == "Constant") {
      ## Intensity = a + b*Intensity
      data[[Intensity.sim]] <- x0[4] + (x0[5] * sim.fit.df[[Intensity.sim]])
    }
    if (baseline == "linear" || baseline == "Linear") {
      ## Intensity = a + b*Intensity + c*B (B = "magnetic flux density")
      data[[Intensity.sim]] <- x0[4] + (x0[5] * sim.fit.df[[Intensity.sim]]) +
        (x0[6] * sim.fit.df[[paste0("Bsim_",B.unit)]])
    }
    if (baseline == "quadratic" || baseline == "Quadratic") {
      ## Intensity = a + b*Intensity + c*B + d*B^2
      data[[Intensity.sim]] <- x0[4] + (x0[5] * sim.fit.df[[Intensity.sim]]) +
        (x0[6] * sim.fit.df[[paste0("Bsim_",B.unit)]]) +
        (x0[7] * (sim.fit.df[[paste0("Bsim_",B.unit)]])^2)
    }
    #
    return(data[[Intensity.sim]])
    #
  }
  #
  # ====================== (DEFAULT) PARAMETER GUESSES =======================
  #
  ## fixing parameters in the main optim. (`optim_fn()`) function below
  #
  ## initial parameter guesses for the optimization and definition
  ## 1. g values
  limits.params1a <- optim.params.init[1] - 0.001
  limits.params1b <- optim.params.init[1] + 0.001
  #
  ## 2. linewidths
  ## Gauss
  limits.params2a <- 0.8 * optim.params.init[2]
  limits.params2b <- 1.2 * optim.params.init[2]
  ## Lorentz
  limits.params3a <- 0.8 * optim.params.init[3]
  limits.params3b <- 1.2 * optim.params.init[3]
  #
  ## 3. constant/offset
  limits.params4a <- optim.params.init[4] - 0.001
  limits.params4b <- optim.params.init[4] + 0.001
  #
  ## 4. intensity multiplication coeff.
  limits.params5a <- 0.75 * optim.params.init[5]
  limits.params5b <- 1.25 * optim.params.init[5]
  ## lower together
  lower.limits <- c(
    limits.params1a, ## g lower
    limits.params2a, ## Delta BG lower
    limits.params3a, ## Delta BL lower
    limits.params4a, ## baseline constant/offset lower
    limits.params5a ## intensity multiplication lower
  )
  #
  ## condition for linear and/or quadratic baseline
  lower.limits <- switch(
    3 - baseline.cond.fn(baseline.correct = baseline.correct),
    c(lower.limits,-5,-5),
    c(lower.limits,-5),
    lower.limits
  )
  ## upper together
  upper.limits <- c(
    limits.params1b, ## g upper
    limits.params2b, ## Delta BG upper
    limits.params3b, ## Delta BL upper
    limits.params4b, ## baseline constant/offset upper
    limits.params5b ## intensity multiplication upper
  )
  upper.limits <- switch(
    3 - baseline.cond.fn(baseline.correct = baseline.correct),
    c(upper.limits,5,5),
    c(upper.limits,5),
    upper.limits
  )
  #
  ## limits for A couplings
  if (is.null(nuclear.system.noA)){
    lower.limits <- lower.limits
    upper.limits <- upper.limits
  } else {
    ## individual optimization limits for As
    ## + first of all => function for A - limits
    A.limits.fun <- function(id){
      #
      A.lower.limits <- 0.875 * optim.params.init[id]
      A.upper.limits <- 1.125 * optim.params.init[id]
      #
      return(list(
        lower = A.lower.limits,
        upper = A.upper.limits
      ))
    }
    #
    A.low.bounds <- c() ## initialize vectors
    A.up.bounds <- c()
    if (baseline.correct == "constant" || baseline.correct == "Constant") {
      for (a in 6:(5+length(nuclear.system.noA))) {
        A.low.bounds[a - 5] <- A.limits.fun(id = a)$lower
        A.up.bounds[a - 5] <- A.limits.fun(id = a)$upper
      }
    }
    if (baseline.correct == "linear" || baseline.correct == "Linear") {
      for (a in 7:(6+length(nuclear.system.noA))) {
        A.low.bounds[a - 6] <- A.limits.fun(id = a)$lower
        A.up.bounds[a - 6] <- A.limits.fun(id = a)$upper
      }
    }
    if (baseline.correct == "quadratic" || baseline.correct == "Quadratic") {
      for (a in 8:(7+length(nuclear.system.noA))) {
        A.low.bounds[a - 7] <- A.limits.fun(id = a)$lower
        A.up.bounds[a - 7] <- A.limits.fun(id = a)$upper
      }
    }
    #
    ## actual `limits`
    lower.limits <- c(lower.limits,A.low.bounds)
    upper.limits <- c(upper.limits,A.up.bounds)
  }
  optim.params.lower <- if (is.null(optim.params.lower)) lower.limits else optim.params.lower
  optim.params.upper <- if (is.null(optim.params.upper)) upper.limits else optim.params.upper
  #
  # ================== Redefinition of `optim.params.length` ===============
  # ===================== in order to be more flexible =====================
  ## ...difference between the upper and lower limits might be `0`
  #
  if (any((optim.params.upper - optim.params.lower) == 0)) {
    if (is.null(optim.params.fix.id)) {
      optim.params.length <-
        length(optim.params.init) -
        sum((optim.params.upper - optim.params.lower) == 0)
    }
  } else {
    optim.params.length <- length(optim.params.init) -
      length(optim.params.fix.id)
    ## if `optim.params.fix.id = NULL` --> `length(optim.params.fix.id) = 0`
  }
  #
  # ================== GENERAL FUNCTION FOR OPTIMIZATION ====================
  #
  ## because it depends on method (`method`), function (`fun`)
  ## and initial params (`x.0`), define it accordingly
  optim_fn <- function(fun,method,x.0){
    optim.list <- optim_for_EPR_fitness(x.0 = x.0,
                                        fn = fun,
                                        method = method,
                                        ## if fixed -> automatically switched to `x.0`:
                                        lower = optim.params.lower,
                                        upper = optim.params.upper,
                                        ## fixing (no optim.) parameters/elements
                                        ## for optimization:
                                        fix.optim.x.0.id = optim.params.fix.id,
                                        #
                                        data = data.spectr.expr,
                                        nucs.system = nuclear.system.noA,
                                        Intensity.sim = Intensity.sim,
                                        lineG.content = lineG.content,
                                        baseline = baseline.correct,
                                        B.unit = B.unit,
                                        Nmax.evals = Nmax.evals,
                                        ...)
    #
    return(optim.list)
  }
  #
  ## =========== OWN OPTIMIZATION which can be performed also WITH SEVERAL =========
  ## =========== CONSECUTIVE METHODS DEPENDING on the `optim.method` ===============
  ## ============================== VECTOR LENGTH ==================================
  #
  ## --------------------------- STARTING VALUES -----------------------------
  optimization.list <- c()
  best.fit.params <- c()
  optim.params.init.list <- list()
  optim.params.init.list[[1]] <- optim.params.init
  #
  ## -------------------------- FITTING WEIGHTS -----------------------------
  # redefinition of `fit.weights`
  fit.weights <-
    if (is.null(fit.weights)) rep(1,times = nrow(data.spectr.expr)) else fit.weights
  #
  ## conditions for `fit.weights`
  if (any(fit.weights <= 0)) {
    stop(" All `fit.weights` elements must be non-zero and positive !
           Check your weights for any values <= 0 .")
  }
  if (length(fit.weights) != nrow(data.spectr.expr)) {
    stop(" The length of `fit.weights` does not match\n
           that of the `data.spectr.expr` (number of points) ! \n
           They must equal ! ")
  }
  #
  ## ------------------------------ MESSAGE ----------------------------------
  ## essential message pointing to calculation by the actual method,
  ## corresponding to progress of `optim.method` in the loop
  msg.base <- "EPR simulation parameters are currently being optimized by  "
  #
  # function to print message before/after the individual optimization method
  fun.msg.method.time <-
    function(
    msg.show = msg.optim.progress,
    msg.main = msg.base,
    time = "before",
    method.optim,
    x ## number in seq. related to loop
    ) {
      if (isTRUE(msg.show)) {
        if (time == "before") {
          cat("\n") # or comment if using `message`
          cat("\r", # or replace by `message`
              msg.main,
              toupper(method.optim),
              ";  method  ",x,
              "  of  ",
              length(optim.method),
              rep("...",x),"\n"
          )
          #
        } else if (time == "after") {
          #
          cat("\n") # or comment if using `message`
          cat("\r", # or replace by `message`
              "Done!"," (",
              round((x / length(optim.method)),digits = 2) * 100,
              " %)  ",
              " elapsed time ",
              round(as.numeric(
                difftime(time1 = end.tm, time2 = start.tm, units = "secs")
              ), 3), " s","\n"
          )
        }
      } else {
        return(invisible(NULL))
      }
    }
  #
  ## --------------------- ALL METHODS - ITERATIONS (LOOP): -----------------------
  for (m in seq(optim.method)) {
    if (optim.method[m] == "levenmarq"){
      ## LSQ or DIFF. FUNCTIONS
      ## "levenmarq" is defined by residuals, NOT by sum of the residual squares !!
      min_residuals_lm <- function(data,
                                   nucs.system,
                                   Intensity.sim,
                                   lineG.content,
                                   baseline,
                                   B.unit,
                                   par,w = fit.weights){
        sqrt(w) * (data[[Intensity.expr]] -
          fit_sim_params_par(data,
                             nucs.system,
                             Intensity.sim,
                             lineG.content,
                             baseline,
                             B.unit,
                             par))
        ## `sqrt()` because the whole expression is squared
        ## and summed up for `minpack.lm::nls.lm()`
      }
      #
      # message + time before optimization
      fun.msg.method.time(time = "before",method.optim = optim.method[m],x = m)
      ## see definition function above
      #
      if (isTRUE(msg.optim.progress)) {start.tm <- Sys.time()} # stop watch time, before :-)
      #
      optimization.list[[m]] <- optim_fn(fun = min_residuals_lm,
                                         method = "levenmarq",
                                         x.0 = optim.params.init.list[[m]])
      #
      # message + time after optimization
      if (isTRUE(msg.optim.progress)) {end.tm <- Sys.time()} # stop watch time, after :-)
      #
      fun.msg.method.time(time = "after",method.optim = optim.method[m],x = m)
      #
    }
    if (optim.method[m] == "pswarm"){
      ## LSQ FUNCTION
      min_residuals_ps <- function(data,
                                   nucs.system,
                                   Intensity.sim,
                                   lineG.content,
                                   baseline,
                                   B.unit,
                                   par,w = fit.weights){
        sum(w * (data[[Intensity.expr]] -
               fit_sim_params_par(data,
                                  nucs.system,
                                  Intensity.sim,
                                  lineG.content,
                                  baseline,
                                  B.unit,
                                  par))^2)
      }
      #
      # message + time before optimization
      fun.msg.method.time(time = "before",method.optim = optim.method[m],x = m)
      #
      if (isTRUE(msg.optim.progress)) {start.tm <- Sys.time()} # stop watch time, before :-)
      #
      optimization.list[[m]] <- optim_fn(fun = min_residuals_ps,
                                         method = "pswarm",
                                         x.0 = optim.params.init.list[[m]])
      #
      # message + time after optimization
      if (isTRUE(msg.optim.progress)) {end.tm <- Sys.time()} # stop watch time, after :-)
      #
      fun.msg.method.time(time = "after",method.optim = optim.method[m],x = m)
      #
    }
    ## summarizing for all `nloptr` methods (condition)
    if (isTRUE(optim.nloptr.method.cond(optimize.method = optim.method[m]))){
      ## LSQ FUNCTION
      min_residuals_nl <- function(data,
                                   nucs.system,
                                   Intensity.sim,
                                   lineG.content,
                                   baseline,
                                   B.unit,
                                   x0,w = fit.weights){
        sum(w * (data[[Intensity.expr]] -
               fit_sim_params_x0(data,
                                 nucs.system,
                                 Intensity.sim,
                                 lineG.content,
                                 baseline,
                                 B.unit,
                                 x0))^2)
      }
      #
      # message + time before optimization
      fun.msg.method.time(time = "before",method.optim = optim.method[m],x = m)
      #
      if (isTRUE(msg.optim.progress)) {start.tm <- Sys.time()} # stop watch time, before :-)
      #
      optimization.list[[m]] <- optim_fn(fun = min_residuals_nl,
                                         method = optim.method[m],
                                         x.0 = optim.params.init.list[[m]])
      #
      # message + time after optimization
      if (isTRUE(msg.optim.progress)) {end.tm <- Sys.time()} # stop watch time, after :-)
      #
      fun.msg.method.time(time = "after",method.optim = optim.method[m],x = m)
      #
    }
    #
    ## best parameters as input (`optim.params.init.list`) for the next loop
    ## if several subsequent `optim.method` applied
    best.fit.params[[m]] <- optimization.list[[m]]$par
    if (length(optim.method) > 1) {
      if (m < length(optim.method)) {
        optim.params.init.list[[m+1]] <- best.fit.params[[m]]
      }
    }
    #
  }
  # =================== THE BEST PARAMS. VECTOR INTO FUNCTION ====================
  # ======================= GENERATE SIMULATION BEST FIT =========================
  #
  last.method <- length(optim.method)
  #
  ## based on last algorithm generate simulated intensity column
  ## (corresponding to `best.fit.params`) in the original
  ## `data.spectr.expr` data frame
  if (optim.method[last.method] == "levenmarq" ||
      optim.method[last.method] == "pswarm"){
    #
    # use function defined at the beginning of the script
    data.spectr.expr[[Intensity.sim]] <-
      fit_sim_params_par(
        data = data.spectr.expr,
        nucs.system = nuclear.system.noA,
        Intensity.sim = Intensity.sim,
        lineG.content = lineG.content,
        baseline = baseline.correct,
        B.unit = B.unit,
        par = best.fit.params[[last.method]]
      )
  }
  ## summarizing for all `nloptr` methods (condition)
  if (isTRUE(optim.nloptr.method.cond(optimize.method = optim.method[last.method]))){
    #
    # use function defined at the beginning of the script
    data.spectr.expr[[Intensity.sim]] <-
      fit_sim_params_x0(
        data = data.spectr.expr,
        nucs.system = nuclear.system.noA,
        Intensity.sim = Intensity.sim,
        lineG.content = lineG.content,
        baseline = baseline.correct,
        B.unit = B.unit,
        x0 = best.fit.params[[last.method]]
      )
  }
  #
  ## ======================== DATA & PLOTTING =============================
  #
  ## final data  new frame and rename columns
  data.sim.expr <- data.spectr.expr %>%
    dplyr::select(
      dplyr::all_of(
        c(paste0("B_",B.unit),
          Intensity.expr,
          Intensity.sim)
      )
    ) %>%
    dplyr::rename_with(
      ~ c("Experiment","Simulation"),
      dplyr::all_of(c(Intensity.expr,Intensity.sim))
    )
  #
  rm(data.spectr.expr) ## not required anymore
  #
  ## calculating the `rowwise` difference between expr. and sim. spectra
  data.sim.expr.resid <- data.sim.expr %>%
    dplyr::rowwise() %>%
    dplyr::mutate(Residuals = .data$Experiment - .data$Simulation)
  ## select only `B` and `Residuals`
  data.sim.expr.resid <- data.sim.expr.resid %>%
    dplyr::select(dplyr::all_of(c(paste0("B_",B.unit),"Residuals")))
  #
  ## results (incl. comparison of experimental and simulated spectra)
  ## depending on `check.fit.plot` which shows only the overlay spectra and best
  ## fitting parameters. Otherwise the entire list (see below) will be returned.
  if (isTRUE(check.fit.plot)){
    ## transformation into long table ("tidy") format for visualization
    data.sim.expr.long <- data.sim.expr %>%
      tidyr::pivot_longer(!dplyr::all_of(paste0("B_",B.unit)),
                          names_to = "Spectrum",
                          values_to = Intensity.expr) %>%
      dplyr::arrange(.data$Spectrum)
    #
  } else {
    ## for plotting both spectra as publication ready => spectra will be offset
    ## for clarity => recalculate the intensity => shift the simulated intensity
    ## down below by factor of difference between `max()` and `min()`
    Int.diff <- max(data.sim.expr$Experiment) - min(data.sim.expr$Experiment)
    data.sim.expr.long <- data.sim.expr %>%
      ## simulation without baseline
      dplyr::mutate(Simulation_NoBasLin =
                      switch(3-baseline.cond.fn(baseline.correct = baseline.correct),
                             .data$Simulation -
                               best.fit.params[[length(optim.method)]][4] -
                               (best.fit.params[[length(optim.method)]][6] *
                                  .data[[paste0("B_",B.unit)]]) -
                               (best.fit.params[[length(optim.method)]][7] *
                                  .data[[paste0("B_",B.unit)]]^2) -
                               (1.8 * Int.diff),
                             .data$Simulation -
                               best.fit.params[[length(optim.method)]][4] -
                               (best.fit.params[[length(optim.method)]][6] *
                                  .data[[paste0("B_",B.unit)]]) -
                               (1.8 * Int.diff),
                             .data$Simulation -
                               best.fit.params[[length(optim.method)]][4] -
                               (1.8 * Int.diff)
                      )
      ) %>%
      ## offset for clarity
      dplyr::mutate(
        !!rlang::quo_name("Simulation") := .data$Simulation - (0.9 * Int.diff)
      ) %>%
      tidyr::pivot_longer(!dplyr::all_of(paste0("B_",B.unit)),
                          names_to = "Spectrum",
                          values_to = Intensity.expr) %>%
      dplyr::arrange(.data$Spectrum)
  }
  #
  ## Adding residuals and `pure` simulation (without baseline)
  ## to the overall data frame which will be returned
  ## in the case of `check.fit.plot = FALSE`
  data.sim.expr$Residuals <- data.sim.expr.resid$Residuals
  data.sim.expr <- data.sim.expr %>%
    dplyr::mutate(
      Simulation_NoBasLin =
        switch(3-baseline.cond.fn(baseline.correct = baseline.correct),
               .data$Simulation -
                 best.fit.params[[length(optim.method)]][4] -
                 (best.fit.params[[length(optim.method)]][6] *
                    .data[[paste0("B_",B.unit)]]) -
                 (best.fit.params[[length(optim.method)]][7] *
                    .data[[paste0("B_",B.unit)]]^2),
               .data$Simulation -
                 best.fit.params[[length(optim.method)]][4] -
                 (best.fit.params[[length(optim.method)]][6] *
                    .data[[paste0("B_",B.unit)]]),
               .data$Simulation -
                 best.fit.params[[length(optim.method)]][4]
        )

    )
  #
  ## -------------------------- Residual Analysis (Plots) -----------------------------
  #
  ## CONSIDER DATA => `data.sim.expr`
  #
  ## add weighted residuals to `data.fit` / `data.sim.expr`
  if (!all(fit.weights == 1)) { ## because the weights are re-defined (see above)
    data.sim.expr$Weighted_Residuals <-
      sqrt(fit.weights) * data.sim.expr$Residuals ## √fit.weights x Residuals
  }
  #
  resid.anal.simple.list <-
    plot_eval_RA_forFit(
      data.fit = data.sim.expr,
      residuals = "Residuals",
      fitted = "Simulation",
      resid.xlab = "Simulated EPR Intensity Fit",
      k = optim.params.length, ## actual number of optimized parameters
      weighted.fit = switch(
        2 - all(fit.weights == 1),
        FALSE,
        TRUE
      )
    )
  #
  ## calculate `cov()` and `cor()` (covariance + corr. matrices) using
  ## the 'Experiment,Simulation,Residuals' data frame (also depending
  ## on`fit.wights`)
  vec.slct.cor.cov <-
    switch(
      2 - all(fit.weights == 1),
      c("Experiment","Simulation","Residuals"),
      c("Experiment","Simulation","Residuals","Weighted_Residuals")
    )
  df.for.cov.cor <-
    resid.anal.simple.list$df %>%
    dplyr::select(
      dplyr::all_of(
        vec.slct.cor.cov
      )
    )
  #
  df.cov <- stats::cov(df.for.cov.cor)
  #
  ## fuction to select either "Pearson" | "Spearman" | "Kendall"
  ## correlation coefficient
  df.cor.fn <-  function(method = c("pearson","spearman","kendall")) {
    #
    method <- tolower(method)
    ## redefinition
    method <- if (length(method) > 1) "pearson" else method
    #
    return(stats::cor(df.for.cov.cor,method = method))
  }
  #
  ## --------------- AIC and BIC (Akaike and Bayesian) Metrics ----------------
  #
  ## see e.g. https://doi.org/10.1177/0049124104268644,
  ## https://www.amazon.com/Model-Selection-Multimodel-Inference-Information-Theoretic/dp/0387953647,
  ## https://www.jstor.org/stable/41413993,
  ## https://onlinelibrary.wiley.com/doi/pdf/10.1002/9781118856406.app5,
  ## https://rpubs.com/RRD27/ts7
  #
  ## see also the function `eval_ABIC_forFit` automatic recognition
  ## of residual/error distribution
  AB.ic.list <-
    eval_ABIC_forFit(
      data.fit = data.sim.expr,
      residuals = "Residuals",
      k = optim.params.length ## number of parameters (actual) to be optimized
    )
  #
  #
  # ---------------- add initial simulation only if `check.fit.plot = TRUE` ------------------
  #
  ## Add INITIAL (corresponding to `optim.params.init`) SIMULATION to spectra
  #
  ## ...first of all, create initial `nuclear.system` =>
  if (isTRUE(check.fit.plot)) {
    if (!is.null(nuclear.system.noA)){
      A.init <- switch(3-baseline.cond.fn(baseline.correct = baseline.correct),
                       optim.params.init[8:(7+length(nuclear.system.noA))],
                       optim.params.init[7:(6+length(nuclear.system.noA))],
                       optim.params.init[6:(5+length(nuclear.system.noA))]
      )
      A.init <- round(A.init,digits = 3)
      nucs.system.init <- c()
      for (j in seq(nuclear.system.noA)) {
        nucs.system.init[[j]] <- c(nuclear.system.noA[[j]],A.init[j])
        nucs.system.init[[j]] <- as.list(nucs.system.init[[j]])
      }
    } else {
      nucs.system.init <- NULL
    }
    ##...initial simulation data frame + 1.) extract and create list for DeltaBs
    DeltaB.init <- c()
    DeltaB.init <- Map(function(p,q) {
      DeltaB.init[[p]] <- if (optim.params.init[q] == 0) NULL else optim.params.init[q]
    },
    c(1,2),
    c(2,3)
    )
    sim.df.init <-
      eval_sim_EPR_iso(g.iso = optim.params.init[1],
                       B.unit = B.unit,
                       instrum.params = instrum.params,
                       natur.abund = TRUE,
                       nuclear.system = nucs.system.init,
                       lineSpecs.form = lineSpecs.form,
                       lineGL.DeltaB = DeltaB.init,
                       lineG.content = lineG.content,
                       Intensity.sim = Intensity.expr)$df
    ## `Intensity.expr` due to `data.sim.expr.long` (see its creation above)
    #
    ## intensity based on baseline
    Intens.init.baseline.switch <-
      switch(3-baseline.cond.fn(baseline.correct = baseline.correct),
             ((optim.params.init[6] * sim.df.init[[paste0("Bsim_",B.unit)]]) +
                (optim.params.init[7] * (sim.df.init[[paste0("Bsim_",B.unit)]])^2)),
             (optim.params.init[6] * sim.df.init[[paste0("Bsim_",B.unit)]]),
             0
      )
    ## finally, the initial sim intensity =>
    ## from `optim.params.init` (
    sim.df.init[[Intensity.expr]] <-
      optim.params.init[4] +
      (optim.params.init[5] * sim.df.init[[Intensity.expr]]) +
      Intens.init.baseline.switch
    #
    ## and rename and select only required columns
    sim.df.init <- sim.df.init %>%
      dplyr::select(
        dplyr::all_of(c(paste0("Bsim_",B.unit),Intensity.expr))
      ) %>%
      dplyr::rename_with(~ c(paste0("B_",B.unit)),
                         dplyr::all_of(c(paste0("Bsim_",B.unit)))
      )
    #
    ## create a column "Spectrum" (repeat "Init_Sim")
    ## in order to `bind_rows` with `data.sim.expr.long` =>
    sim.df.init[["Spectrum"]] <-
      rep("Simulation_Init",times = nrow(sim.df.init))
    #
    ## finally, `bind_rows` => both data frames together
    data.sim.expr.long <-
      data.sim.expr.long %>%
      dplyr::bind_rows(sim.df.init) %>%
      dplyr::arrange(.data$Spectrum)
  }
  #
  # --------------------------- MAIN PLOTS (SPECTRA) ----------------------------------
  #
  ## plotting all spectra
  ## condition to present the intensity =>
  ylab <- switch(2-grepl("deriv|Deriv",lineSpecs.form),
                 bquote(d * italic(I)[EPR] ~ "/" ~ d * italic(B) ~ ~"(" ~ p.d.u. ~ ")"),
                 bquote(italic(Intensity) ~ ~"(" ~ p.d.u. ~ ")")
  )
  #
  ## visual limits for plotting
  Blim.long.data <- c(
    min(data.sim.expr.long[[paste0("B_",B.unit)]]),
    max(data.sim.expr.long[[paste0("B_",B.unit)]])
  )
  ## redefinition of the `Blim`
  Blim <- if (is.null(Blim)) Blim.long.data else Blim
  #
  if (isTRUE(check.fit.plot)){
    ## display both overlay spectra (upper part) and residuals
    ## (lower part) in 1 col. by `{patchwork}`
    plot.sim.expr.upper <- ggplot(data = data.sim.expr.long) +
      geom_line(aes(x = .data[[paste0("B_",B.unit)]],
                    y = .data[[Intensity.expr]],
                    color = .data$Spectrum),
                linewidth = 0.75) +
      scale_color_manual(values = c("darkcyan","magenta","blue2"), #4C4CFF
                         labels = c("Experiment\n",
                                    "Best\nSimulation Fit\n",
                                    "Initial\nSimulation")
      ) +
      labs(title = "EPR Simulation Fit",
           color = NULL,
           x = NULL,
           y = ylab) +
      coord_cartesian(xlim = Blim) +
      plot_theme_In_ticks() +
      theme(legend.text = element_text(size = 13))
    #
    plot.sim.expr.lower <- ggplot(data = data.sim.expr.resid) +
      geom_line(aes(x = .data[[paste0("B_",B.unit)]],
                    y = Residuals),
                color = "black",
                linewidth = 0.75,
                alpha = 0.75) +
      labs(title = "Residuals (Experiment - Best Simulation Fit)",
           x = bquote(italic(B)~~"("~.(B.unit)~")"),
           y = switch(2-grepl("deriv|Deriv",lineSpecs.form),
                      bquote(Diff. ~ ~ d*italic(I)[EPR]~ ~"/"~ ~d*italic(B) ~ ~ ~ "(" ~ p.d.u. ~ ")"),
                      bquote(Diff. ~ ~ italic(Intensity) ~ ~"(" ~ p.d.u. ~ ")")
           )
      ) +
      coord_cartesian(xlim = Blim) +
      plot_theme_In_ticks()
    #
    ## entire plot
    plot.sim.expr <-
      wrap_plots(plot.sim.expr.upper,
                 plot.sim.expr.lower,
                 ncol = 1)
    #
  } else {
    plot.sim.expr <- ggplot(data = data.sim.expr.long) +
      geom_line(aes(x = .data[[paste0("B_",B.unit)]],
                    y = .data[[Intensity.expr]],
                    color = .data$Spectrum),
                linewidth = 0.75) +
      scale_color_manual(values = c("darkcyan","magenta","darkblue"),
                         labels = c("Experiment\n",
                                    "Simulation\n+Baseline Fit\n",
                                    "Simulation\n-Baseline Fit")) +
      labs(color = NULL,
           x = bquote(italic(B)~~"("~.(B.unit)~")"),
           y = ylab) +
      coord_cartesian(xlim = Blim) +
      plot_theme_NoY_ticks() +
      theme(legend.text = element_text(size = 13))
  }
  #
  ## ==================== BASIC OPTIMIZATION INFORMATION/STATISTICS ======================
  #
  ## final list components depending on method
  min.rss <- c()
  N.evals <- c()
  N.converg <- c()
  for(m in seq(optim.method)){
    if (optim.method[m] == "levenmarq"){
      min.rss[[m]] <-
        optimization.list[[m]]$deviance ## The min sum of the squared residual vector.
      # fn.min <- optimization.list$fvec ## The result of the last `fn` evaluation; i.e. the residuals.
      N.evals[[m]] <-
        optimization.list[[m]]$niter ## The number of iterations/evaluations completed before termination.
      N.converg[[m]] <-
        optimization.list[[m]]$rsstrace ## Sum of squares at each iteration.
    }
    if (optim.method[m] == "pswarm"){
      min.rss[[m]] <-
        optimization.list[[m]]$value ## The value of `fn` corresponding to best `par`.
      ## because `fn` is sum of squares
      N.evals[[m]] <-
        optimization.list[[m]]$counts ## A three-element vector containing the number of function
      ## evals., the number of iterations, and the number of restarts.
      N.converg[[m]] <-
        optimization.list[[m]]$convergence ## An integer code. `0` indicates that the algorithm
      ## terminated by reaching the absolute tolerance; otherwise:
      ## `1` Maximum number of function evaluations reached.
      ## `2` Maximum number of iterations reached.
      ## `3` Maximum number of restarts reached.
      ## `4` Maximum number of iterations without improvement reached.

    }
    ## summarizing for all `nloptr` methods (condition)
    if (isTRUE(optim.nloptr.method.cond(optimize.method = optim.method[m]))){
      min.rss[[m]] <-
        optimization.list[[m]]$value ## the function value corresponding to `par`.
      ## because function is sum of squares
      N.evals[[m]] <-
        optimization.list[[m]]$iter ## number of (outer) iterations, see `Nmax.evals`.
      N.converg[[m]] <-
        optimization.list[[m]]$convergence ## integer code indicating successful completion (> 0)
      ## or a possible error number (< 0).
    }
  }
  #
  ## ================================= RESULTS =============================
  #
  if (isTRUE(check.fit.plot)) {
    ## finally add residuals to `data.sim.expr.long`
    data.sim.expr.resids <- data.sim.expr.resid %>%
      dplyr::rename_with(~ c(Intensity.expr),dplyr::all_of("Residuals"))
    #
    data.sim.expr.resids[["Spectrum"]] <-
      rep("Residuals",times = nrow(data.sim.expr.resids))
    #
    data.sim.expr.long <-
      data.sim.expr.long %>%
      dplyr::bind_rows(data.sim.expr.resids) %>%
      dplyr::arrange(.data$Spectrum)
  }
  #
  # return list, vector, data frame ...
  if (isTRUE(output.list.forFitSp)) {
    ## final optimized parameters (+ min.rss + sd of residuals) from the last `optim.method`
    ## if `length(optim.method) > 0`
    result.vec <- c(
      best.fit.params[[length(optim.method)]],
      min.rss[[length(optim.method)]],
      resid.anal.simple.list$measures[["sd"]], ## residual sd
      resid.anal.simple.list$measures[["mad"]], ## residual MAD
      AB.ic.list$abic.vec[1], ## AIC
      AB.ic.list$abic.vec[2] ## BIC
    )
    #
    result <- list(params = result.vec,plot = plot.sim.expr)
    ## and/or add `df = result.df`
    #
  } else {
    #
    ## names corresponding to `best.fit.params`,
    ## also depending on baseline correction and number of A(s)
    names.start <- c(
      "g_iso",
      paste0("DeltaBG_",B.unit),
      paste0("DeltaBL_",B.unit),
      "const_BaselinCoeff",
      "Intensity_MultiplCoeff"
    )
    if (is.null(nuclear.system.noA)) {
      #
      ## ---------------- As names ---------------
      names.A <- NULL
      #
      ## ---------- list with best/optimized As ----------
      nuclear.system.A <- NULL
      #
    } else {
      ## what is the length of the list (how many nuclear groups)
      nucle_us_i <- sapply(
        1:length(nuclear.system.noA),
        function(e) { nuclear.system.noA[[e]][[1]] }
      )
      #
      ##  --------------- As names -------------------
      #
      names.A <-
        sapply(
          1:length(nucle_us_i),
          function(n) { paste0("A",n,"_MHz") }
        )
      #
      ## ---------- list with best/optimized As ----------
      A.best.vec <-
        best.fit.params[[last.method]][
          ((length(best.fit.params[[last.method]]) -
              length(nucle_us_i) + 1):length(best.fit.params[[last.method]]))
        ]
      #
      nuclear.system.A <- c()
      for (j in seq(nuclear.system.noA)) {
        nuclear.system.A[[j]] <- c(nuclear.system.noA[[j]],A.best.vec[j])
        nuclear.system.A[[j]] <- as.list(nuclear.system.A[[j]])
      }
      #
    }
    ## --------------------------- Additional names --------------------------
    names.baseline <-
      switch( ## lin. + quadrat. coeffs. for baseline
        3-baseline.cond.fn(baseline.correct = baseline.correct),
        c("lin_BaselinCoeff","quad_BaselinCoeff"),
        "lin_BaselinCoeff",
        NULL
      )
    names.best.fit.pars <-
      c(names.start,names.baseline,names.A)
    #
    ## check the length of `names` and the corresponding
    ## `best.fit.params` (! ...which is actually list !),
    ## therefore select `[[1]]` -> only the first method is OK,
    ## all additional possesses the same length
    if (length(names.best.fit.pars) != length(unlist(best.fit.params[[1]]))) {
      warning("The length of the `best.fit.params` vector\n
              does not match to that of its corresponding names.\n
              The length must be ",length(optim.params.init)," !")
    }
    #
    ## --------- final list components (switching between `check.fit.plot` condition) --------
    result <- list(
      plot = plot.sim.expr,
      ra = resid.anal.simple.list,
      best.fit.params = best.fit.params,
      best.fit.par.names = names.best.fit.pars,
      nuclear.system = nuclear.system.A,
      spec.expr.params = instrum.params,
      df = switch(2-check.fit.plot,
                  data.sim.expr.long,
                  data.sim.expr),
      min.rss = min.rss,
      abic = AB.ic.list, ## list
      ## covariance of "Experiment,Simulation,Residuals" data frame:
      cov.df = df.cov,
      ## correlation of "Experiment,Simulation,Residuals" data frame:
      cor.df = df.cor.fn, ## function based on "method": c("pearson","spearman","kendall")
      N.evals = N.evals,
      N.converg = N.converg
    )
  }
  #
  return(result)
  #
}
