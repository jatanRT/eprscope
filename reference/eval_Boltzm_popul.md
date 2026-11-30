# Population of Conformers/Molecules based on the Boltzmann Energy Distribution

Evaluation of molecule/conformer abundances based on their free energies
and the Boltzmann distribution. Eventually, these can be used to
calculate the Boltzmann weighted average of a specific property (e.g.
EPR hyperfine splitting/coupling constants) at a defined temperature.

## Usage

``` r
eval_Boltzm_popul(
  energies,
  Temp.K = 298.15,
  energy.unit = c("kJ/mol", "J/mol", "cal/mol", "kcal/mol", "Hartree", "eV"),
  degeneracies = rep(1, length(energies)),
  energy.names = names(energies)
)
```

## Arguments

- energies:

  Numeric vector of (Gibbs free) energies of all considered
  conformers/molecules, obtained by the (quantum chemical) computations.
  Values must correspond to a selected `energy.unit` argument.

- Temp.K:

  Numeric value of temperature (in **K**elvin) for which the entire
  population is calculated. **Default**: `Temp.K = 298.15` (room
  temperature).

- energy.unit:

  Character string, corresponding to energy unit of the `energies`
  argument. **Default**: `energy.unit = "kJ/mol"`. Additional units like
  `"J/mol"`, `"kcal/mol"`, `"cal/mol"`, `"eV"` or `"Hartree"` are
  available as well.

- degeneracies:

  Numeric vector of degeneracies (the number of microscopic states,
  giving the same energy) related to the `energies` argument.
  **Default**: `degeneracies` is equal to vector of `1`s with the length
  of the `energies`.

- energy.names:

  Vector of character strings, denoting the individual names of the
  `energies`, e.g.
  `energy.names = c(conformer_01,conformer_02,conformer_03,...)`. If the
  `energies` is not a named vector, it automatically assigns `NULL`
  (**default**).

## Value

List of the following elements:

- abundances:

  Numeric vector of all individual abundances in \\\\\\. If the
  `energies` argument is named vector, then it uses the same names for
  the labeling of abundances. If converted into fractions, they can be
  used to calculate the weighted property/quantity of the molecular
  structure like the hyperfine splitting/coupling constants of a
  radical.

- cum.abundances:

  Numeric vector of cumulative abundances in \\\\\\. If the `energies`
  argument is named vector, then it uses those names also for the
  labeling.

## Details

Often, flexible molecules do not exist as a single structure. At a
specific temperature they are found as a mixture of two or several
conformers, each one populated according to its free energy. Therefore,
if we measure a quantity (e.g. NMR shifts, optical rotation/activity or
EPR hyperfine splitting constants, \\a\\), it comes from all of them at
once and for such a reason to calculate that property only for the
lowest energy structure is not correct. Thus, one needs a Boltzmann
weighted average over the all relevant conformers. For that purpose, the
individual conformer abundances (\\a_i\\) must be available (depending
on their energies, \\\varepsilon_i\\) for a specific temperature (see
the argument `Temp.K`), and these can be expressed by a general form of
Boltzmann distribution like (including the degeneracies \\g_i\\):
\$\$a_i = 100\\ (g_i\\\exp\[-\Delta \varepsilon_i/(C\\T)\])\\/\\(\sum_i
g_i\\\exp\[-\Delta \varepsilon_i/(C\\T)\])\$\$ where \\\Delta
\varepsilon_i = \varepsilon_i-\min(\varepsilon)\\, the coefficient
\\100\\ converts the fractions into \\\\\\ and the general constant
\\C\\ depends on the energy unit (see also the corresponding
`energy.unit` function argument). For molar energies (e.g. `"kJ/mol"` or
`"kcal/mol"`), the \\C\\ equals to \\R\\ (molar gas constant, optionally
multiplied by a specific conversion factor), while for the `"Hartree"`
and `"eV"`, the \\C\\ corresponds to \\k\_{\text{B}}\\ (Boltzmann
constant) multiplied by a specific conversion factor. Physical constants
as well as conversion factors are collected from [`{constants}` R
package](https://r-quantities.github.io/constants/index.html). The
individual (Gibbs free) energies come from the quantum chemical
computations (e.g. by semiempirical methods like
[XTB](https://github.com/grimme-lab/xtb), also implemented in [ORCA
quantum chemical
package](https://www.faccts.de/docs/orca/6.1/manual/contents/modelchemistries/semiempirical.html)
or by density functional theory, DFT). For the actual function they are
defined by the `energies` argument, in the form of a numeric vector.

## References

Roussel MR (2021). "Foundation of Chemical Kinetics Lecture 2: The
Boltzmann Distribution",
<https://people.uleth.ca/~roussel/C4000foundations/slides/02Boltzmann.pdf>.

Levine IN (2009). *Physical Chemistry*, 6th edition. McGraw-Hill, ISBN
978-0-072-53862-5,
<https://books.google.cz/books/about/Physical_Chemistry.html?id=L5juAAAAMAAJ&redir_esc=y>.

Engelhardt L, Lopez del Puerto M, Chonacky N (2015). "Simple and
Synergistic Ways to Understand the Boltzmann Distribution Function."
*Am. J. Phys.*, **83**(9), 787-793, <https://doi.org/10.1119/1.4923204>.

Elstner M, Cui Q, Gruden M (2024). *Introduction to Statistical
Thermodynamics, A Molecular Perspective*, 1st edition. Springer, ISBN
978-3-031-54993-9,
<https://link.springer.com/book/10.1007/978-3-031-54994-6>.

Göpel W, Wiemhöfer H-D (2000). *Statistische Thermodynamik*, erste
Auflage, Spektrum Akademischer Verlag Heidelberg/Springer, ISBN
978-3-86025-278-9, <https://link.springer.com/book/9783860252789>.

## See also

Other Evaluations and Quantum Chemistry:
[`eval_gFactor_QCHcomp()`](https://jatanrt.github.io/eprscope/reference/eval_gFactor_QCHcomp.md),
[`rearrange_aAiso_QCHcomp()`](https://jatanrt.github.io/eprscope/reference/rearrange_aAiso_QCHcomp.md),
[`rearrange_aAiso_QCHorgau()`](https://jatanrt.github.io/eprscope/reference/rearrange_aAiso_QCHorgau.md)

## Examples

``` r
## conformers of diclofenac, analyzed by ORCA
## quantum chemistry package, check out:
## https://www.faccts.de/docs/orca/6.1/tutorials/prop/goat.html,
#
## Conformer   Energy      Degen.   % total   % cumul.
##           (kcal/mol)
## ------------------------------------------------------
##   0         0.000          1      75.54      75.54
##   1         0.976          1      14.56      90.10
##   2         1.991          1       2.62      92.72
##   3         2.028          1       2.46      95.18
##   4         2.413          1       1.29      96.47
##   5         2.572          1       0.98      97.45
##   6         2.621          1       0.91      98.36
##   7         2.799          1       0.67      99.03
##   8         3.339          1       0.27      99.30
##   9         3.420          1       0.24      99.53
##   10        3.781          1       0.13      99.66
##   11        3.827          1       0.12      99.78
##   12        4.027          1       0.08      99.86
##   13        4.373          1       0.05      99.91
##   14        4.614          1       0.03      99.94
##   15        4.624          1       0.03      99.97
##   16        4.752          1       0.02     100.00
##   17        5.951          1       0.00     100.00
## -------------------------------------------------------
## therefore, the energy input is represented
## by the 2nd column (`energies` without names)
Energies <- c( ## relative energies in kcal/mol
  0.000,0.976,1.991,2.028,2.413,2.572,
  2.621,2.799,3.339,3.420,3.781,3.827,
  4.027,4.373,4.614,4.624,4.752,5.951
)
#
## abundances calculation at 298.15 K
abund.list.a <-
  eval_Boltzm_popul(
    energies = Energies,
    energy.unit = "kcal/mol"
  )
#
## compare abundances with those from
## the 4th column `% total`
abund.list.a$abundances
#>  [1] 75.55 14.55  2.62  2.46  1.29  0.98  0.91  0.67  0.27  0.24  0.13  0.12
#> [13]  0.08  0.05  0.03  0.03  0.02  0.00
#
## compare the cumulative ones with those
## from the 5th column `% cumul.`
abund.list.a$cum.abundances
#>  [1]  75.55  90.09  92.72  95.18  96.47  97.45  98.36  99.03  99.30  99.53
#> [11]  99.66  99.78  99.86  99.91  99.94  99.97 100.00 100.00
#
## generate names for the energies
names.conf <- sapply(
  1:18,function(a) {
    paste0("Conformer_",LETTERS[a])
  }
)
names(Energies) <- names.conf
#
## abundances calculation
abund.list.b <-
  eval_Boltzm_popul(
    energies = Energies,
    energy.unit = "kcal/mol"
  )
#
## now, returned abundances (in %)
## with their corresponding names
abund.list.b$abundances
#> Conformer_A Conformer_B Conformer_C Conformer_D Conformer_E Conformer_F 
#>       75.55       14.55        2.62        2.46        1.29        0.98 
#> Conformer_G Conformer_H Conformer_I Conformer_J Conformer_K Conformer_L 
#>        0.91        0.67        0.27        0.24        0.13        0.12 
#> Conformer_M Conformer_N Conformer_O Conformer_P Conformer_Q Conformer_R 
#>        0.08        0.05        0.03        0.03        0.02        0.00 
#
#
## example of an aminoxyl spin trapping adduct
## and its conformes analyzed by the XTB
## (semiempirical extended tight-binding method) in ORCA
#
## Conformer     Energy     Degen.   % total   % cumul.
##             (kcal/mol)
## ------------------------------------------------------
##   0          0.000         1      16.32      16.32
##   1          0.007         1      16.14      32.46
##   2          0.224         1      11.18      43.63
##   3          0.244         1      10.81      54.44
##   4          0.371         1       8.73      63.17
##   5          0.381         1       8.58      71.76
##   6          0.383         1       8.55      80.31
##   7          0.386         1       8.51      88.81
##   8          0.556         1       6.39      95.20
##   9          0.751         1       4.59      99.79
##   10         2.590         1       0.21     100.00
## ------------------------------------------------------
#
## `energies` vector (2nd column)
Energies.rad <- c(
  0.000,0.007,0.224,0.244,
  0.371,0.381,0.383,0.386,
  0.556,0.751,2.590
)
#
abund.list.rad <-
  eval_Boltzm_popul(
    energies = Energies.rad,
    energy.unit = "kcal/mol"
  )
#
## check out the abundancies
abund.list.rad$abundances
#>  [1] 16.32 16.13 11.18 10.81  8.73  8.58  8.55  8.51  6.39  4.59  0.21
#
## vector of hyperfine couplings (1H) in MHz,
## corresponding to all 10 conformers
As <- c(
  6.98,6.04,8.08,7.21,7.00,8.08,
  7.21,5.34,6.91,9.18,4.55
)
#
frac.abund.rad <-
  abund.list.rad$abundances * 0.01
#
## weighted A(1H) in MHz
sum(As * frac.abund.rad) %>% round(digits = 3)
#> [1] 7.044

```
