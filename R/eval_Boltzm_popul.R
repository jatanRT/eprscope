#'
#' Population of Conformers/Molecules based on the Boltzmann Energy Distribution
#'
#'
#' @family Evaluations and Quantum Chemistry
#'
#'
#' @description
#'   Evaluation of molecule/conformer abundances based on their free energies and the Boltzmann distribution.
#'   Eventually, these can be used to calculate the Boltzmann weighted average of a specific property
#'   (e.g. EPR hyperfine splitting/coupling constants) at a defined temperature.
#'
#'
#' @details
#'   Often, flexible molecules do not exist as a single structure. At a specific temperature they are found
#'   as a mixture of two or several conformers, each one populated according to its free energy. Therefore,
#'   if we measure a quantity (e.g. NMR shifts, optical rotation/activity or EPR hyperfine splitting constants, \eqn{a}),
#'   it comes from all of them at once and for such a reason to calculate that property only for the lowest energy structure
#'   is not correct. Thus, one needs a Boltzmann weighted average over the all relevant conformers. For that purpose,
#'   the individual conformer abundances (\eqn{a_i}) must be available (depending on their energies, \eqn{\varepsilon_i})
#'   for a specific temperature (see the argument \code{Temp.K}), and these can be expressed by a general form of Boltzmann
#'   distribution like (including the degeneracies \eqn{g_i}):
#'   \deqn{a_i = 100\, (g_i\,\exp[-\Delta \varepsilon_i/(C\,T)])\,/\,(\sum_i g_i\,\exp[-\Delta \varepsilon_i/(C\,T)])}
#'   where \eqn{\Delta \varepsilon_i = \varepsilon_i-\min(\varepsilon)}, the coefficient \eqn{100} converts the fractions
#'   into \eqn{\%} and a general constant \eqn{C} depends on the energy unit (see also the corresponding \code{energy.unit}
#'   function argument). For molar energies (e.g. \code{"kJ/mol"} or \code{"kcal/mol"}), the \eqn{C} equals to \eqn{R}
#'   (molar gas constant, optionally multiplied by a specific conversion factor), while for the \code{"Hartree"}
#'   and \code{"eV"}, the \eqn{C} corresponds to \eqn{k_{\text{B}}} (Boltzmann constant) multiplied
#'   by a specific conversion factor. Physical constants as well as conversion factors are collected from
#'   \href{https://r-quantities.github.io/constants/index.html}{\code{{constants}} R package}.
#'   The individual (Gibbs free) energies come from the quantum chemical computations (e.g. by semiempirical
#'   methods like \href{https://github.com/grimme-lab/xtb}{XTB}, also implemented in
#'   \href{https://www.faccts.de/docs/orca/6.1/manual/contents/modelchemistries/semiempirical.html}{ORCA quantum chemical package}
#'   or by density functional theory, DFT). For the actual function they are defined by the \code{energies} argument,
#'   in the form of a numeric vector.
#'
#'
#' @references
#'   Roussel MR (2021). "Foundation of Chemical Kinetics Lecture 2: The Boltzmann Distribution",
#'   \url{https://people.uleth.ca/~roussel/C4000foundations/slides/02Boltzmann.pdf}.
#'
#'  Levine IN (2009). \emph{Physical Chemistry}, 6th edition. McGraw-Hill, ISBN 978-0-072-53862-5,
#'  \url{https://books.google.cz/books/about/Physical_Chemistry.html?id=L5juAAAAMAAJ&redir_esc=y}.
#'
#'  Engelhardt L, Lopez del Puerto M, Chonacky N (2015). "Simple and Synergistic Ways to Understand the Boltzmann
#'  Distribution Function." \emph{Am. J. Phys.}, \strong{83}(9), 787-793, \url{https://doi.org/10.1119/1.4923204}.
#'
#'  Elstner M, Cui Q, Gruden M (2024). \emph{Introduction to Statistical Thermodynamics, A Molecular Perspective},
#'  1st edition. Springer, ISBN 978-3-031-54993-9, \url{https://link.springer.com/book/10.1007/978-3-031-54994-6}.
#'
#'  Göpel W, Wiemhöfer H-D (2000). \emph{Statistische Thermodynamik}, erste Auflage, Spektrum Akademischer Verlag
#'  Heidelberg/Springer, ISBN 978-3-86025-278-9, \url{https://link.springer.com/book/9783860252789}.
#'
#'
#' @param energies Numeric vector of (Gibbs free) energies of all considered conformers/molecules,
#'   obtained by the (quantum chemical) computations. Values must correspond to a selected \code{energy.unit} argument.
#' @param Temp.K Numeric value of temperature (in \strong{K}elvin) for which the entire population is calculated.
#'   \strong{Default}: \code{Temp.K = 298.15} (room temperature).
#' @param energy.unit Character string, corresponding to energy unit of the \code{energies} argument. \strong{Default}:
#'   \code{energy.unit = "kJ/mol"}. Additional units like \code{"J/mol"}, \code{"kcal/mol"}, \code{"cal/mol"},
#'   \code{"eV"} or \code{"Hartree"} are available as well.
#' @param degeneracies Numeric vector of degeneracies (the number of microscopic states, giving the same energy) related
#'   to the \code{energies} argument. \strong{Default}: \code{degeneracies} is equal to vector of \code{1}s with the length
#'   of the \code{energies}.
#' @param energy.names Vector of character strings, denoting the individual names of the \code{energies},
#'   e.g. \code{energy.names = c(conformer_01,conformer_02,conformer_03,...)}. If the \code{energies} is not a named
#'   vector, it automatically assigns \code{NULL} (\strong{default}).
#'
#'
#' @returns List of the following elements:
#'   \describe{
#'   \item{abundances}{Numeric vector of all individual abundances in \eqn{\%}. If the \code{energies} argument
#'   is named vector, then it uses the same names for the labeling of abundances. If converted into fractions,
#'   they can be used to calculate the weighted property/quantity of the molecular structure
#'   like the hyperfine splitting/coupling constants of a radical.}
#'   \item{cum.abundances}{Numeric vector of cumulative abundances in \eqn{\%}. If the \code{energies} argument
#'   is named vector, then it uses those names also for the labeling.}
#'   }
#'
#'
#' @examples
#' ## conformers of diclofenac, analyzed by ORCA
#' ## quantum chemistry package, check out:
#' ## https://www.faccts.de/docs/orca/6.1/tutorials/prop/goat.html,
#' #
#' ## Conformer   Energy      Degen.   % total   % cumul.
#' ##           (kcal/mol)
#' ## ------------------------------------------------------
#' ##   0         0.000          1      75.54      75.54
#' ##   1         0.976          1      14.56      90.10
#' ##   2         1.991          1       2.62      92.72
#' ##   3         2.028          1       2.46      95.18
#' ##   4         2.413          1       1.29      96.47
#' ##   5         2.572          1       0.98      97.45
#' ##   6         2.621          1       0.91      98.36
#' ##   7         2.799          1       0.67      99.03
#' ##   8         3.339          1       0.27      99.30
#' ##   9         3.420          1       0.24      99.53
#' ##   10        3.781          1       0.13      99.66
#' ##   11        3.827          1       0.12      99.78
#' ##   12        4.027          1       0.08      99.86
#' ##   13        4.373          1       0.05      99.91
#' ##   14        4.614          1       0.03      99.94
#' ##   15        4.624          1       0.03      99.97
#' ##   16        4.752          1       0.02     100.00
#' ##   17        5.951          1       0.00     100.00
#' ## -------------------------------------------------------
#' ## therefore, the energy input is represented
#' ## by the 2nd column (`energies` without names)
#' Energies <- c( ## relative energies in kcal/mol
#'   0.000,0.976,1.991,2.028,2.413,2.572,
#'   2.621,2.799,3.339,3.420,3.781,3.827,
#'   4.027,4.373,4.614,4.624,4.752,5.951
#' )
#' #
#' ## abundances calculation at 298.15 K
#' abund.list.a <-
#'   eval_Boltzm_popul(
#'     energies = Energies,
#'     energy.unit = "kcal/mol"
#'   )
#' #
#' ## compare abundances with those from
#' ## the 4th column `% total`
#' abund.list.a$abundances
#' #
#' ## compare the cumulative ones with those
#' ## from the 5th column `% cumul.`
#' abund.list.a$cum.abundances
#' #
#' ## generate names for the energies
#' names.conf <- sapply(
#'   1:18,function(a) {
#'     paste0("Conformer_",LETTERS[a])
#'   }
#' )
#' names(Energies) <- names.conf
#' #
#' ## abundances calculation
#' abund.list.b <-
#'   eval_Boltzm_popul(
#'     energies = Energies,
#'     energy.unit = "kcal/mol"
#'   )
#' #
#' ## now, returned abundances (in %)
#' ## with their corresponding names
#' abund.list.b$abundances
#' #
#' #
#' ## example of an aminoxyl spin trapping adduct
#' ## and its conformes analyzed by the XTB
#' ## (semiempirical extended tight-binding method) in ORCA
#' #
#' ## Conformer     Energy     Degen.   % total   % cumul.
#' ##             (kcal/mol)
#' ## ------------------------------------------------------
#' ##   0          0.000         1      16.32      16.32
#' ##   1          0.007         1      16.14      32.46
#' ##   2          0.224         1      11.18      43.63
#' ##   3          0.244         1      10.81      54.44
#' ##   4          0.371         1       8.73      63.17
#' ##   5          0.381         1       8.58      71.76
#' ##   6          0.383         1       8.55      80.31
#' ##   7          0.386         1       8.51      88.81
#' ##   8          0.556         1       6.39      95.20
#' ##   9          0.751         1       4.59      99.79
#' ##   10         2.590         1       0.21     100.00
#' ## ------------------------------------------------------
#' #
#' ## `energies` vector (2nd column)
#' Energies.rad <- c(
#'   0.000,0.007,0.224,0.244,
#'   0.371,0.381,0.383,0.386,
#'   0.556,0.751,2.590
#' )
#' #
#' abund.list.rad <-
#'   eval_Boltzm_popul(
#'     energies = Energies.rad,
#'     energy.unit = "kcal/mol"
#'   )
#' #
#' ## check out the abundancies
#' abund.list.rad$abundances
#' #
#' ## vector of hyperfine couplings (1H) in MHz,
#' ## corresponding to all 10 conformers
#' As <- c(
#'   6.98,6.04,8.08,7.21,7.00,8.08,
#'   7.21,5.34,6.91,9.18,4.55
#' )
#' #
#' frac.abund.rad <-
#'   abund.list.rad$abundances * 0.01
#' #
#' ## weighted A(1H) in MHz
#' sum(As * frac.abund.rad) %>% round(digits = 3)
#'
#'
#' @export
#'
#'
eval_Boltzm_popul <- function(energies,
                              Temp.K = 298.15,
                              energy.unit = c("kJ/mol", "J/mol", "cal/mol", "kcal/mol","Hartree","eV"),
                              degeneracies = rep(1, length(energies)),
                              energy.names = names(energies)) {
  #
  ## 'Temporary' processing variables
  . <- NULL
  #
  ## --------------------------------- Conditions -----------------------------------
  #
  energy.unit <- energy.unit %>% `if`(length(energy.unit) > 1,"kJ/mol", .)
  ## match.arg(energy.unit) can be also applied
  if (!any(grepl(energy.unit,"kJ/mol|J/mol|cal/mol|kcal/mol|Hartree/mol|eV"))) {
    stop(" Only defined 'energy units' (see the corresp. argument) are allowed ! ")
  }
  #
  if (!is.numeric(energies) || length(energies) == 0L) {
    stop(" The `energies` argument must be a non-empty numeric vector ! ")
  }
  #
  if (anyNA(energies) || any(!is.finite(energies))) {
    stop(" The `energies` argument must contain only finite values.")
  }
  #
  if (length(Temp.K) != 1L ||
      !is.finite(Temp.K) ||
      Temp.K <= 0) {
    stop(" The `Temp.K` argument must be one positive finite value in kelvin ! ")
  }
  #
  if (length(degeneracies) != length(energies) ||
      anyNA(degeneracies) ||
      any(!is.finite(degeneracies)) ||
      any(degeneracies <= 0)) {
    stop(" The `degeneracies` argument must contain one positive value per energy ! ")
  }
  #
  ## ------------------------ Physical Constants ------------------------------
  #
  ## get/collect physical constants from `{constants}` R 📦
  kB <- constants::syms$k ## Boltzmann, J * K^{-1}
  Nav <- constants::syms$na ## Avogadro's number, mol^{-1}
  eV_J <- constants::syms$evj ## electron volt, J
  Hartree_J <- constants::syms$hrj ## Hartree energy, J
  Calorie <- 4.184 ## Calorie, J
  #
  ## ---------------------- Calculation of Populations ----------------------------
  #
  ## constant, depending on `energy.unit`
  C <- switch(
    energy.unit,
    "J/mol"    = kB * Nav, ## R = kB * Nav
    "kJ/mol"   = kB * Nav / 1e+3,
    "cal/mol"  = (kB * Nav) / Calorie,
    "kcal/mol" = (kB * Nav) / (Calorie * 1e+3),
    "Hartree"  = kB / Hartree_J,
    "eV" = kB / eV_J
  )
  #
  deltaE <- energies - min(energies)
  log.weight <- log(degeneracies) - (deltaE / (C * Temp.K))
  #
  # numerically stable normalization + abundance in %
  weight <- exp(log.weight - max(log.weight))
  abundance <- 100 * weight / sum(weight)
  #
  ## cumulative abund. in %
  cum.abund <- sapply(
    seq(abundance),
    function(a) { sum(abundance[1:a]) }
  )
  #
  if (!is.null(energy.names)) {
    names(abundance) <- energy.names
    names(cum.abund) <- energy.names
  }
  #
  abund.list <- list(
    ## abundance of conformers in % :
    abundances = round(abundance,digits = 2),
    ## cumulative abundance of conformers in % :
    cum.abundances = round(cum.abund,digits = 2)
  )
  #
  return(abund.list)
  #
}
#
