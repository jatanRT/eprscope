# Simulation of Isotropic EPR Spectra Consisting of Several Components

This is an extension of the "basic" EPR simulation provided by the
[`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md)
function, where one can combine several simulated EPR spectra
(components), even with (partial) overlay, into one spectrum
corresponding to sum of all those components. Such processing might be
useful for the simulation of EPR spectra with satellites, especially of
those consisted of naturally occurring isotopes, like the one presented
in `Examples`.

## Usage

``` r
eval_sim_EPR_iso_combo(
  instrum.params = c(Bcf = 3500, Bsw = 200, Npoints = 2048, mwGHz = 9.8),
  B.unit = "G",
  path_to_dsc_par = NULL,
  origin = NULL,
  radicals.system,
  lineSpecs.form = "derivative",
  Intensity.sim = "dIeprSim_over_dB",
  plot.sim.interact = NULL
)
```

## Arguments

- instrum.params:

  Named numeric vector, containing instrumental parameters required for
  the simulation =\>

  |  |  |
  |----|----|
  | `Bcf` | "central field" (magnetic flux density, \\B\_{\text{CF}}\\) |
  | `Bsw` | "sweep width" (magnetic flux density recording region, \\B\_{\text{SW}}\\) |
  | `Npoints` | number of spectral points (corresponding to resolution) within the "sweep width" |
  | `mwGHz` | applied microwave frequency in `GHz` to record the continuous wave (CW) EPR spectrum |

  **Default** values are chosen to cover the EPR spectra of common
  organic radicals. If `instrum.params = NULL` then parameters must be
  provided by the `path_to_dsc_par` as well as by `origin` arguments.

- B.unit:

  Character string, pointing to unit of magnetic flux density which is
  to be presented on \\B\\-axis of the EPR spectrum, like `"G"` (Gauss),
  `"mT"` (millitesla) or `"T"` (tesla), **default**: `B.unit = "G"`. THE
  UNIT MUST BE SHARED ACROSS ALL RELEVANT B-ARGUMENTS like `cf` and `sw`
  within the `instrum.params` AS WELL AS within THOSE IN `lineGL.DeltaB`
  !

- path_to_dsc_par:

  Character string, path (can be also acquired by the
  [`file.path`](https://rdrr.io/r/base/file.path.html)) to `.DSC/.dsc`
  or `.par` (depending on the OS, see `origin` argument) `text` files
  including all instrumental parameters from the EPR machine.
  **Default**: `path_to_dsc_par = NULL` in case if the `instrum.params`
  is already defined. IF the `instrum.params = NULL` then BOTH the
  `path_to_dsc_par` AS WELL AS the `origin` MUST BE DEFINED !

- origin:

  Character string, corresponding to software which was used to obtain
  the EPR spectra on spectrometers, because the files are slightly
  different, whether they were recorded by the "WinEpr"
  (`origin = "winepr"`) or by the "Xenon". **Default**: `origin = NULL`
  in case no file is used to extract the parameters (i.e. exactly if
  `path_to_dsc_par = NULL`).

- radicals.system:

  Nested/Complex list with the elements corresponding to simulation
  parameters for each EPR spectral component/element. For an individual
  list (radical/element), the structure below must be followed:

  |  |  |
  |----|----|
  | `g.iso` | numeric value, guess of the isotropic *g*-factor |
  | `nuclear.system` | list, containing information about the interacting nuclei (can be also `NULL`), e.g. `list("14N", 1, 45)`, also nested list (like `list(list("1H",2,24),list("14N",1,45))`), if more than one group of equivalent nuclei is considered, can be used as well (for details, please refer to the [`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md) documentation) |
  | `natur.abund` | logical, whether the natural abundance of interacting nuclei is considered for the calculation (see the [`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md) documentation) |
  | `lineG.content` | numeric value (between `0` and `1`), referring to the content of Gaussian line form |
  | `lineGL.DeltaB` | list of two values (can also contain `NULL`), corresponding to *Gaussian* and *Lorentzian* linewidths, respectively (see the [`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md) for details), e.g. `list(0.5,0.5)` or `list(0.5,NULL)` |
  | `Intensity.sim.factor` | numeric factor, multiplication of simulated intensity for better agreement with the observation/experiment |

  Therefore, the individual lists might be defined as environmental
  variables prior to own simulation like already presented in
  `Examples`, e.g.
  `Radical01 <- list(g.iso = 2.0059,nuclear.system = list("14N",1,45), natur.abund = TRUE,lineG.content = 0.6,lineGL.DeltaB = list(0.5,0.4),Intensity.sim.factor = 0.8)`.
  Finally, the the own simulation can be called by the
  `eval_sim_EPR_iso_combo(radicals.system = list(Radical01,Radical02))`
  (for the two radicals/components, see also `Examples`).

- lineSpecs.form:

  Character string, describing either `"derivative"` (**default**) or
  `"integrated"` (i.e. `"absorption"` which can be used as well) line
  form of the analyzed EPR spectrum/data.

- Intensity.sim:

  Character string, pointing to column of simulated EPR intensity within
  the related output data frame. **Default**:
  `Intensity.sim = "dIeprSim_over_dB"`.

- plot.sim.interact:

  Character string, indicating the interactive plot outputs, to
  visualize either individual `"components"` or `"sum"` of all
  components. As **default**, the interactive plot is switched off
  (`plot.sim.interact = NULL`).

## Value

List of the following data frames and plots in case of
`plot.sim.interact = NULL` =\>

- df:

  Long-format data frame with the simulated EPR spectral components
  `Radical_A`, `Radical_B`, `Radical_C`, ... (e.g. representing the
  individual radicals) as a categorical variable + magnetic flux
  density, intensity as well as their sigmoid integral column/variable.

- df.areas:

  Data frame with the simulation components `Radical_A`, `Radical_B`,
  `Radical_C`...and their corresponding double/single integrals (or
  `areas`) as well as relative ratios to the overall integral sum
  (`weighted_areas`).

- df.sum:

  Data frame with the overall intensity (+ magnetic flux density) as
  well as integral sum from all simulation components.

- plot.components:

  Overlay plot object with all simulated components and their
  corresponding intensities defined by the `Intensity.sim.factor`.

- plot.sum:

  Plot object, displaying the sum of all simulation components.

If `plot.sim.interact` is activated (i.e. possesses either
`"components"` or `"sum"` values) interactive plots (based on `plotly`)
are presented either with all individual components or with the overall
simulated EPR spectrum sum, respectively.

## See also

Other Simulations and Optimization:
[`eval_ABIC_forFit()`](https://jatanrt.github.io/eprscope/reference/eval_ABIC_forFit.md),
[`eval_CCC_forFit()`](https://jatanrt.github.io/eprscope/reference/eval_CCC_forFit.md),
[`eval_sim_EPR_iso()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md),
[`eval_sim_EPR_isoFit()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit.md),
[`eval_sim_EPR_isoFit_space()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit_space.md),
[`eval_sim_EPR_isoFitb()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFitb.md),
[`optim_for_EPR_fitness()`](https://jatanrt.github.io/eprscope/reference/optim_for_EPR_fitness.md),
[`plot_eval_EPRtheo_mltiplet()`](https://jatanrt.github.io/eprscope/reference/plot_eval_EPRtheo_mltiplet.md),
[`plot_eval_RA_forFit()`](https://jatanrt.github.io/eprscope/reference/plot_eval_RA_forFit.md),
[`quantify_EPR_Sim_series()`](https://jatanrt.github.io/eprscope/reference/quantify_EPR_Sim_series.md),
[`smooth_EPR_Spec_by_npreg()`](https://jatanrt.github.io/eprscope/reference/smooth_EPR_Spec_by_npreg.md)

## Examples

``` r
## Simulation of EPR spectrum of TEMPO (aminoxyl)
## radical with 13C satellites and hyperfine coupling
## constants A(1 x 14N) = 48 MHz, A(1 x 13C) = 18.2 MHz,
## the latter 13C may appear on 4 different
## positions (methyl carbons) => therefore the overall
## probability to find it at any position is
## approx. 4,4% (1.1% per one 13C), the additional
## two quaternary α-Carbons are not considered
## see e.g. https://doi.org/10.1016/j.mencom.2014.09.018,
#
## individual components/radicals
Component01 <- list(
  g.iso = 2.0059,
  nuclear.system = list("14N",1,48),
  natur.abund = FALSE,
  lineG.content = 1,
  lineGL.DeltaB = list(1.3,NULL),
  Intensity.sim.factor = 0.956 / 3
)
#
Component02 <- list(
  g.iso = 2.0059,
  nuclear.system =
    list(list("14N",1,48),
         list("13C",1,18.2)
    ),
  natur.abund = FALSE,
  lineG.content = 1,
  lineGL.DeltaB = list(1.3,NULL),
  Intensity.sim.factor = 0.044 / 6
)
#
## simulation
sim.tempo.13c <-
  eval_sim_EPR_iso_combo(
    radicals.system = list(
      Component01,
      Component02
    )
  )
#
## simulated spectrum/plot:
sim.tempo.13c$plot.sum +
ggplot2::coord_cartesian(xlim = c(3425,3550))

#
## ...and the corresponding data frame:
options(pillar.sigfig = 5) ## prevent rounding
#
tempo.df.sum <- sim.tempo.13c$df.sum
tempo.df.sum[1000:1005, ]
#> # A tibble: 6 × 4
#>   Bsim_mT Bsim_G Sim_sigmoid_Integ dIeprSim_over_dB_Sum
#>     <dbl>  <dbl>             <dbl>                <dbl>
#> 1  349.76 3497.6            2.0450          -4.3104e- 9
#> 2  349.77 3497.7            2.0450          -1.8064e- 9
#> 3  349.78 3497.8            2.0450          -7.3952e-10
#> 4  349.79 3497.9            2.0450          -2.9859e-10
#> 5  349.80 3498.0            2.0450          -1.1670e-10
#> 6  349.81 3498.1            2.0450          -4.4561e-11
#
## data frame with all components:
sim.tempo.13c$df[1000:1005,]
#> # A tibble: 6 × 6
#> # Groups:   Sim_Components [1]
#>   Sim_Components Bsim_G Bsim_mT  Bsim_T dIeprSim_over_dB Sim_sigmoid_Integs
#>   <fct>           <dbl>   <dbl>   <dbl>            <dbl>              <dbl>
#> 1 Radical_A      3497.6  349.76 0.34976      -3.7180e-25             1.9550
#> 2 Radical_A      3497.7  349.77 0.34977      -7.2914e-26             1.9550
#> 3 Radical_A      3497.8  349.78 0.34978      -1.3975e-26             1.9550
#> 4 Radical_A      3497.9  349.79 0.34979      -2.6633e-27             1.9550
#> 5 Radical_A      3498.0  349.80 0.34980      -4.8771e-28             1.9550
#> 6 Radical_A      3498.1  349.81 0.34981      -8.7289e-29             1.9550
#
## areas/integrals
sim.tempo.13c$df.areas
#> # A tibble: 2 × 3
#>   Sim_Components Sim_areas weighted_Sim_areas
#>   <fct>              <dbl>              <dbl>
#> 1 Radical_A        2.9327            0.95600 
#> 2 Radical_B        0.13497           0.043999
#
#
## Simulation of BMPO spin trap *OH radical
## adduct consisting of two diastereomers (A,B),
## see at https://doi.org/10.1016/S0891-5849(01)00619-0
#
## indivudual components/diastereomers
DiastereomerA <- list(
  g.iso = 2.005,
  nuclear.system =
    list(
      list("14N",1,38.06),# 13.6 G
      list("1H",1,34.52), # 12.3 G
      list("1H",1,1.85)   # 0.70 G
      ),
  natur.abund = TRUE,
  lineG.content = 1,
  lineGL.DeltaB = list(1.05,NULL),
  Intensity.sim.factor = 0.816
)
#
DiastereomerB <- list(
  g.iso = 2.005,
  nuclear.system =
    list(
      list("14N",1,37.8), # 13.5 G
      list("1H",1,42.96), # 15.3 G
      list("1H",1,1.74)   # 0.60 G
      ),
  natur.abund = TRUE,
  lineG.content = 1,
  lineGL.DeltaB = list(1.05,NULL),
  Intensity.sim.factor = 0.184
)
#
## simulation
sim.hobmpo.spec <-
  eval_sim_EPR_iso_combo(
    radicals.system = list(
      DiastereomerA,
      DiastereomerB
    )
  )
#
## preview of both components and the overall
## EPR simulation, using
## the `{patchwork}` R package,
## see also at
## https://patchwork.data-imaginist.com/
library(patchwork)
(sim.hobmpo.spec$plot.sum +
 ggplot2::coord_cartesian(xlim = c(3420,3560))
) + (sim.hobmpo.spec$plot.components +
    ggplot2::coord_cartesian(xlim = c(3420,3560))
) + patchwork::plot_layout(
  ncol = 1,
  axis_titles = "collect"
)

#
## ...and the corresponding areas/integrals
sim.hobmpo.spec$df.areas
#> # A tibble: 2 × 3
#>   Sim_Components Sim_areas weighted_Sim_areas
#>   <fct>              <dbl>              <dbl>
#> 1 Radical_A        0.81283            0.81600
#> 2 Radical_B        0.18328            0.18400

```
