# Least-Squares Fitting of Isotropic EPR Spectra by Simulations

Least-squares (OLS or WLS) fitting of the simulated spectrum onto the
experimental one represents an important step in the analysis of EPR
spectra. Parameters of the simulated spectrum like \\g\_{\text{iso}}\\;
coupling constants (in `MHz`) \\A\_{\text{iso}}\\ for each group of
equivalent nuclei; linewidth (either \\\Delta B\_{\text{pp}}\\ or
\\FWHM\\ depending on the `lineSpecs.form` argument); spectral baseline
(see the `baseline.correct` argument) and finally the intensity
(multiplication coefficient) are optimized by methods listed in the
[`optim_for_EPR_fitness`](https://jatanrt.github.io/eprscope/reference/optim_for_EPR_fitness.md).
The `lineG.content` corresponding parameter is the only one, which needs
to be varied "manually". For an extended version of this function
(including automatic `lineG.content` variations), please refer to the
[`eval_sim_EPR_isoFit_space`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit_space.md).
A more visual form of the actual function is represented by the
[`eval_sim_EPR_isoFitb`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFitb.md).

## Usage

``` r
eval_sim_EPR_isoFit(
  data.spectr.expr,
  Intensity.expr = "dIepr_over_dB",
  Intensity.sim = "dIeprSim_over_dB",
  nu.GHz,
  B.unit = "G",
  Blim = NULL,
  nuclear.system.noA = NULL,
  baseline.correct = "constant",
  lineG.content = 0.5,
  lineSpecs.form = "derivative",
  optim.method = "neldermead",
  optim.params.init,
  optim.params.fix.id = NULL,
  optim.params.lower = NULL,
  optim.params.upper = NULL,
  Nmax.evals = 512,
  fit.weights = NULL,
  check.fit.plot = TRUE,
  msg.optim.progress = TRUE,
  output.list.forFitSp = FALSE,
  ...
)
```

## Arguments

- data.spectr.expr:

  Data frame object/table, containing the experimental spectral data
  with the magnetic flux density (`"B_mT"` or `"B_G"`) and the intensity
  (see the `Intensity.expr` argument) columns.

- Intensity.expr:

  Character string, pointing to column name of the experimental EPR
  intensity within the original `data.spectr.expr`. **Default**:
  `dIepr_over_dB`.

- Intensity.sim:

  Character string, pointing to column name of the simulated EPR
  intensity within the related output data frame. **Default**:
  `Intensity.sim = "dIeprSim_over_dB"`.

- nu.GHz:

  Numeric value, microwave frequency in `GHz`.

- B.unit:

  Character string, denoting the magnetic flux density unit e.g.
  `B.unit = "G"` (gauss, **default**) or `B.unit = "mT"`/`"T"`
  (millitesla/tesla).

- Blim:

  Numeric vector, magnetic flux density in `mT`/`G` corresponding to
  lower and upper **visual limit** of the selected \\B\\-region, such as
  `Blim = c(3495.4,3595.4)`. **Default**: `Blim = NULL` (corresponding
  to the entire \\B\\-range of EPR spectrum). **This does not correspond
  to simulation fit data region !**. If narrower \\B\\-region (in
  comparison to the original one) is required to fit the EPR spectrum,
  the filtering has to be done prior to own fitting procedure. For
  example, if the original data frame (`df.spectr.orgin` within 200 G),
  of the experimental EPR spectrum, should be fitted within the region
  of `B = c(3450,3550)` (100 G), following operation must be performed:
  `df.spectr.actuall <- df.spectr.origin |> dplyr::filter(dplyr::between(B_G,3450,3550))`,
  where the `df.spectr.actuall` serves as an input (represented by the
  `data.spectr.expr` argument) for the function.

- nuclear.system.noA:

  List or nested list **without estimated hyperfine coupling constant
  values**, such as `list("14N",1)` or
  `list(list("14N", 2),list("1H", 4),list("1H", 12))`. The \\A\\-values
  are already defined as elements of the `optim.params.init`
  argument/vector. If the EPR spectrum does not display any hyperfine
  splitting, the argument definition reads `nuclear.system.noA = NULL`
  (**default**).

- baseline.correct:

  Character string, referring to baseline correction of the
  simulated/fitted spectrum. Corrections like `"constant"`
  (**default**), `"linear"` or `"quadratic"` can be applied.

- lineG.content:

  Numeric value between `0` and `1`, referring to content of the
  *Gaussian* line form. If `lineG.content = 1` (**default**) it
  corresponds to "pure" *Gaussian* line form and if `lineG.content = 0`
  it corresponds to *Lorentzian* one. The value from (0,1) (e.g.
  `lineG.content = 0.5`) represents the linear combination (for the
  example above, with the coefficients 0.5 and 0.5) of both line forms
  =\> so called *pseudo-Voigt*.

- lineSpecs.form:

  Character string, describing either `"derivative"` (**default**) or
  `"integrated"` (i.e. `"absorption"` which can be used as well) line
  form of the analyzed EPR spectrum/data.

- optim.method:

  Character string (vector), setting the optimization method(s) gathered
  within the
  [`optim_for_EPR_fitness`](https://jatanrt.github.io/eprscope/reference/optim_for_EPR_fitness.md).
  **Default**: `optim.method = "neldermead"`. Additionally, several
  consecutive methods can be defined like
  `optim.method = c("levenmarq","neldermead")`, where the best fit
  parameters from the previous method are used as input for the next
  one. In such case, the output is `list` with the elements/vectors from
  each method, in order to see the progress of the optimization.

- optim.params.init:

  Numeric vector with the initial parameter guess (elements) where the
  **first five elements are immutable**

  1.  g-value (g-factor)

  2.  **G**aussian linewidth

  3.  **L**orentzian linewidth

  4.  baseline constant (intercept or offset)

  5.  intensity multiplication constant

  6.  baseline slope (only if `baseline.correct = "linear"` or
      `baseline.correct = "quadratic"`), if
      `baseline.correct = "constant"` it corresponds to the **first
      HFCC** (\\A_1\\)

  7.  baseline quadratic coefficient (only if
      `baseline.correct = "quadratic"`), if
      `baseline.correct = "constant"` it corresponds to the **second
      HFCC** (\\A_2\\), if `baseline.correct = "linear"` it corresponds
      to the **first HFCC** (\\A_1\\)

  8.  additional HFCC (\\A_3\\) if `baseline.correct = "constant"` or if
      `baseline.correct = "linear"` (\\A_2\\), if
      `baseline.correct = "quadratic"` it corresponds to the **first
      HFCC** (\\A_1\\)

  9.  ...additional HFCCs (\\A_k...\\, each vector element is reserved
      only for one \\A\\)

  DO NOT PUT ANY OF THESE PARAMETERS to `NULL`. If the lineshape is
  expected to be pure **L**orentzian or pure **G**aussian then put the
  corresponding vector element to `0`.

- optim.params.fix.id:

  Numeric value/vector of index/indices of the `optim.params.init`,
  corresponding to optimization/simulation parameter(s) to be fixed. For
  example, if the g-Value and the (intensity) multiplication constant
  should not be optimized (their values should be fixed during the
  procedure), the argument must be defined as follows:
  `optim.params.fix.id = c(1,5)` (see also the `optim.params.init`
  description for the simulation/optimized parameters order).
  **Default**: `optim.params.fix.id = NULL`, indicating that none of the
  `optim.params.init` is fixed, i.e. all parameters are optimized within
  their default/defined boundaries (see the `optim.params.lower` and the
  `optim.params.upper`). Alternatively, the parameter value(s) can be
  also adjusted by assigning the `optim.params.init` +
  `optim.params.lower` + `optim.params.upper` elements to the same
  value.

- optim.params.lower:

  Numeric vector (with the same element order like `optim.params.init`)
  with the lower bound constraints. **Default**:
  `optim.params.lower = NULL` which actually equals to
  \\g\_{\text{init}} - 0.001\\, \\0.8\\\Delta B\_{\text{G,init}}\\,
  \\0.8\\\Delta B\_{\text{L,init}}\\, baseline intercept initial
  constant \\- 0.001\\, intensity multiplication initial constant \\=
  0.75\\\text{init}\\, baseline initial slope \\- 5\\ (in case the
  `baseline.correct` is set either to `"linear"` or `"quadratic"`) and
  finally, the baseline initial quadratic coefficient \\- 5\\ (in case
  the `baseline.correct` is set to `"quadratic"`). Default lower limits
  of all hyperfine coupling constant (HFCCs) are set to
  \\0.875\\A\_{\text{init}}\\.

- optim.params.upper:

  Numeric vector (with the same element order like `optim.params.init`)
  with the upper bound constraints. **Default**:
  `optim.params.upper = NULL` which actually equals to
  \\g\_{\text{init}} + 0.001\\, \\1.2\\\Delta B\_{\text{G,init}}\\,
  \\1.2\\\Delta B\_{\text{L,init}}\\, baseline intercept initial
  constant \\+ 0.001\\, intensity multiplication initial constant \\=
  1.25\\\text{init}\\, baseline initial slope \\+ 5\\ (in case the
  `baseline.correct` is set either to `"linear"` or `"quadratic"`) and
  finally, the baseline initial quadratic coefficient \\+ 5\\ (in case
  the `baseline.correct` is set to `"quadratic"`). Default upper limits
  of all HFCCs are set to \\1.125\\A\_{\text{init}}\\.

- Nmax.evals:

  Numeric value, maximum number of function evaluations and/or
  iterations. The only one method, limited by this argument, is
  [`nls.lm`](https://rdrr.io/pkg/minpack.lm/man/nls.lm.html), where
  `Nmax.evals = 1024`. Higher `Nmax.evals` may extremely extend the
  optimization time, therefore the **default** value reads
  `Nmax.evals = 512`. However, the `"pswarm"` method requires at least
  the default or even higher values.

- fit.weights:

  Numeric vector, weights for the simulation fit. **Default**:
  `fit.weights = NULL`. (corresponding to weights of `1`). Their general
  form can be expressed by the \\1 / variance\\ for all of the
  observations/points. If the variance is not known, the vector can be
  estimated from the linear regression of the auxiliary residual plot
  (i.e. \`lin.fit \<- lm(abs(residuals) ~ fitted)\`, also refer to the
  [`plot_eval_RA_forFit`](https://jatanrt.github.io/eprscope/reference/plot_eval_RA_forFit.md)),
  and by the evaluation of \`1 / fitted(lin.fit)^2\` from that auxiliary
  relation. Finally, use those weights for the simulation fit again.
  Such procedure can be repeated several times (in a loop) until the
  fitting parameters do not change. The argument is ONLY ACTIVATED IF
  the residual analysis between the experimental data and the simulation
  fit exhibits heteroscedasticity.

- check.fit.plot:

  Logical, whether to return overlay plot with the initial simulation +
  the best simulation fit + experimental spectrum (including residuals
  in the lower part of the plot, `check.fit.plot = TRUE`, **default**)
  or with the following three spectra (`check.fit.plot = FALSE`): 1.
  experimental, 2. the best simulated one with the baseline fit and 3.
  the best simulated spectrum with the baseline fit subtracted. The
  latter two are offset for clarity, within the plot.

- msg.optim.progress:

  Logical, whether to display message (in the R console) about progress
  of the `optim.method` during the optimization/fitting procedure, e.g.
  `"EPR simulation parameters are currently being optimized by NELDERMEAD, method 1 of 2..."`
  and at the end it shows the elapsed time. **Default**:
  `msg.optim.progress = TRUE`. If `FALSE`, no message is displayed.
  Latter option is especially suitable for the case when
  `output.list.forFitSp = TRUE` (see below). This argument can be
  combined with the optional `eval.optim.progress` (see below or
  described in the
  [`optim_for_EPR_fitness`](https://jatanrt.github.io/eprscope/reference/optim_for_EPR_fitness.md)).

- output.list.forFitSp:

  Logical. If `TRUE`, `list` with the following components will be
  exclusively returned: 1. optimized parameters from the best fit
  (together with the minimum sum of residual squares) and 2. Plot of the
  experimental as well as simulated EPR spectrum depending on
  `check.fit.plot` (see `Value`). Such output is applied for the
  [`eval_sim_EPR_isoFit_space`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit_space.md),
  therefore, the **default** value reads `output.list.final = FALSE`.

- ...:

  additional arguments specified, see also
  [`optim_for_EPR_fitness`](https://jatanrt.github.io/eprscope/reference/optim_for_EPR_fitness.md),
  like `eval.optim.progress = TRUE` (which is `FALSE` by **default**),
  `pswarm.size`, `pswarm.diameter`, `pswarm.type`, `tol.step` +
  `optim.method` depended additional arguments.

## Value

Optimization/Fitting procedure results in vector or data frame or list
depending on the `check.fit.plot` and `output...` arguments.

1.  If `check.fit.plot = TRUE` or `check.fit.plot = FALSE`, the result
    corresponds to list with the following components:

    - plot:

      Visualization of the experimental as well as the best fitted EPR
      simulated spectra. If `check.fit.plot = TRUE`, the overlay plot
      consists of the initial simulation + the best simulation fit +
      experimental spectrum, including residuals in the plot lower part.
      Whereas, if `check.fit.plot = FALSE`, following three spectra are
      available: 1. experimental, 2. the best simulated one with the
      baseline fit and 3. the best simulated spectrum with the baseline
      fit subtracted. The latter two are offset for clarity.

    - ra:

      Simple residual analysis - a list consisting of 4 elements:
      diagnostic plots `plot.rqq()` function, `plot.histDens`; original
      data frame (`df`) with residuals (+ additional weighted residuals
      if `fit.weights` is not `NULL`) and their corresponding
      statistical `measures` vector. For details, please refer to the
      [`plot_eval_RA_forFit`](https://jatanrt.github.io/eprscope/reference/plot_eval_RA_forFit.md).
      Also run the latter with `"Weighted_Residuals"` if `fit.weights`
      is not `NULL`.

    - best.fit.params:

      Vector of the best (final) fitting (optimized) parameters, for
      each corresponding `optim.method`, to simulate the experimental
      EPR spectrum, see also description of the `optim.params.init`.

    - best.fit.par.names:

      Character string vector corresponding to names of the
      `best.fit.params`.

    - nuclear.system:

      List consisting of all considered nuclei, and their optimized
      (best fitted) coupling constants \\A\\ in MHz, which may be used
      for additional EPR simulation (see the
      [`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md)).

    - spec.expr.params:

      Named numeric vector of parameters to record the experimental EPR
      spectrum, equal to `instrum.params` argument from the
      [`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md).
      To be used for additional simulations.

    - df:

      Tidy data frame (table) with the magnetic flux density and
      intensities of the experimental, the best simulated/fitted, as
      well as the initially simulated EPR spectrum and residuals (if
      `check.fit.plot = TRUE`), or wide data frame with the following
      variables / columns (for `check.fit.plot = FALSE`): magnetic flux
      density, intensity of the experimental spectrum, intensity of the
      best simulated one (including the baseline fit), residual
      intensity and finally, the best simulated spectrum intensity
      without the baseline fit.

    - min.rss:

      Minimum sum of residual squares (vector) after the least-square
      procedure.

    - cov.df:

      Covariance `matrix` of a data frame, consisting of EPR
      experimental, simulated (best fit) and the residual intensities as
      columns/variables. Covariance between the experiment and
      simulation should be positive and strong for a decent fit.
      Contrary, the `cov` between the simulation and residuals should be
      ideally close to `0`, indicating no systematic relationship.
      However, the covariance is scale-depended and must be
      "normalized". Therefore, for such a purpose, the correlation is
      defined as shown below.

    - cor.df:

      Function to evaluate correlation `matrix` of a data frame,
      consisting of EPR experimental, simulated (best fit) and residual
      intensities as columns/variables. Such matrix can be additionally
      nicely visualized by a correlation `plot` created by the
      [`corrplot`](https://rdrr.io/pkg/corrplot/man/corrplot.html)
      function. A higher positive correlation (between the experiment
      and the best fit), with the value close to `1`, indicates that
      simulation best fit nicely follows the experimental spectrum.
      Contrary, no clear correlation between the residuals and the
      experimental/fitted EPR intensities must be visible. Therefore,
      such correlation should be ideally close to `0`. Three `methods`
      are available: `"pearson"` (**default**), `"spearman"` (captures
      monotonic relationships) and `"kendall"` (for small data
      ensembles), see also [`cor`](https://rdrr.io/r/stats/cor.html). A
      non-"pearson" method is suitable for data/residuals which are
      hardly described by the normal/Gaussian distribution. However,
      even in such case, the "Pearson" corr. coefficient can still serve
      as a descriptive similarity measure to compare the experimental
      and fitted spectral shapes. In order to figure out whether the
      spectral intensities of the experimental spectrum can be
      reproduced by the simulation fit, one can also use the concordance
      correlation (see
      [`eval_CCC_forFit`](https://jatanrt.github.io/eprscope/reference/eval_CCC_forFit.md)).

    - abic:

      Final (refer to the `optim.method` argument) list, consisting of
      Akaike and Bayesian information criteria (AIC & BIC) vector
      (`abic.vec`) and `message`, denoting the residuals/errors
      distribution, applied to evaluate those criteria. To be used while
      comparing different simulation fits. The lower the (negative)
      values, the better the fit. Please, refer to the
      [`eval_ABIC_forFit`](https://jatanrt.github.io/eprscope/reference/eval_ABIC_forFit.md).

    - N.evals:

      Number of iterations/function evaluations completed before
      termination. If the `pswarm` optimization algorithm is included in
      `optim.method`, the `N.evals` equals to vector with the following
      elements: number of function evaluations, number of iterations
      (per one particle) and the number of restarts.

    - N.converg:

      Vector or simple integer code indicating the successful completion
      of the optimization/fit. In the case of `"levenmarq"` method, the
      vector elements coincide with the sum of residual squares at each
      iteration. If the `optim.method = "pswarm"` is applied, one of the
      following codes can be returned: `0`: algorithm terminated by
      reaching the absolute tolerance, `1`: maximum number of function
      evaluations reached, `2`: maximum number of iterations reached,
      `3`: maximum number of restarts reached, `4`: maximum number of
      iterations without improvement reached. For all the other
      remaining methods (coming from `{nloptr}` package), the integers
      have to be positive to indicate successful convergence.

2.  If `output.list.forFitSp = TRUE`, the function exclusively returns
    list with the two components, which is to be applied for the
    [`eval_sim_EPR_isoFit_space`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit_space.md)
    or similar functions.

    - params:

      A vector, containing the following elements:

      1.  The best fitting (optimized) parameters (related to the
          `optim.params.init` argument).

      2.  Minimum sum of residual squares (corresponding to previous
          item).

      3.  **S**tandard **d**eviation (SD) of residuals, after the
          (final) `optim.method` procedure.

      4.  **M**edian **a**bsolute **d**eviation (MAD) after the (final)
          `optim.method` procedure.

      5.  Akaike Information Criterion/AIC metric (refer to
          [`eval_ABIC_forFit`](https://jatanrt.github.io/eprscope/reference/eval_ABIC_forFit.md)),
          after the (final) `optim.method`.

      6.  Bayesian Information Criterion/BIC metric (refer to
          [`eval_ABIC_forFit`](https://jatanrt.github.io/eprscope/reference/eval_ABIC_forFit.md)),
          after the (final) `optim.method`.

    - plot:

      Visualization of the experimental as well as the best fitted EPR
      simulated spectra depending on the `check.fit.plot`. It
      corresponds either to EPR spectra with residuals or to those with
      baseline correction, (please, refer to the `check.fit.plot`
      argument description).

## Note

In order to guess suitable intensity multiplication constant (please,
refer to the `optim.params.init` argument), one might compare the
intensities of the experimental (`expr`) and simulated (`sim`) EPR
spectrum by one of the interactive or static plot functions (e.g.
[`plot_EPR_Specs`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs.md)
or
[`plot_EPR_Specs2D_interact`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs2D_interact.md))
as well as by the
[`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md).
Accordingly, **the initial intensity multiplication constant** can be
estimated as the ratio **max(`expr` intensity)/max(`sim` intensity) \*
0.25**. The coefficient `0.25(1/4)` is selected in order to be sure that
both of the experimental and initially simulated EPR spectra, in the
graphical output (see the `Value`), are clearly visible if
`check.fit.plot = TRUE`. Otherwise, the spectra may overlay and it will
be difficult to differentiate between them. Of course, any intensity
multiplication coefficient, close to the experimental EPR intensity, can
be applied as a starting point to evaluate the fit.

To fix one or more simulation parameter(s) (i.e. parameter(s) which
is/are not optimized) during the fitting procedure, the corresponding
`optim.parms.lower` as well as the `optim.params.upper` vector
element(s) must equal to that of the `optim.params.init`. Please, refer
to the `Examples` below for the simulation fit of aminoxyl radical EPR
spectrum with bound constraints and fixed A(1 x 14N). An alternative
selection of a non-optimized/fixed simulation parameter can be also done
by using the `optim.params.fix.id` argument, which can be also applied
to fix the simulation parameters when searching for the best fit by the
[`eval_sim_EPR_isoFit_space`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit_space.md).
Therefore, the `optim.params.fix.id` argument just selects an element of
the `optim.params.init` (by its corresponding index) and accordingly,
the selected simulation parameter value won't be optimized.

A simple EPR spectrum analysis by interactive simulation using the
[`plot_eval_ExpSim_app`](https://jatanrt.github.io/eprscope/reference/plot_eval_ExpSim_app.md)
may return an `.R` script/code snippet for the **initial** simulation
**fit** and therefore the user does not have to write (or remember) the
entire code required to run the `eval_sim_EPR_isoFit`. Rather, she/he
can instantly and seamlessly analyze an isotropic EPR spectrum by
optimizing the simulation parameters, right after saving and then
subsequently running of the above-mentioned script.

## See also

Other Simulations and Optimization:
[`eval_ABIC_forFit()`](https://jatanrt.github.io/eprscope/reference/eval_ABIC_forFit.md),
[`eval_CCC_forFit()`](https://jatanrt.github.io/eprscope/reference/eval_CCC_forFit.md),
[`eval_sim_EPR_iso()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md),
[`eval_sim_EPR_isoFit_space()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFit_space.md),
[`eval_sim_EPR_isoFitb()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_isoFitb.md),
[`eval_sim_EPR_iso_combo()`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso_combo.md),
[`optim_for_EPR_fitness()`](https://jatanrt.github.io/eprscope/reference/optim_for_EPR_fitness.md),
[`plot_eval_EPRtheo_mltiplet()`](https://jatanrt.github.io/eprscope/reference/plot_eval_EPRtheo_mltiplet.md),
[`plot_eval_RA_forFit()`](https://jatanrt.github.io/eprscope/reference/plot_eval_RA_forFit.md),
[`quantify_EPR_Sim_series()`](https://jatanrt.github.io/eprscope/reference/quantify_EPR_Sim_series.md),
[`smooth_EPR_Spec_by_npreg()`](https://jatanrt.github.io/eprscope/reference/smooth_EPR_Spec_by_npreg.md)

## Examples

``` r
## loading built-in example dataset which is simple
## EPR spectrum of the aminoxyl radical:
aminoxyl.data.path <-
  load_data_example(file = "Aminoxyl_radical_a.DTA")
aminoxyl.data <-
  readEPR_Exp_Specs(
    path_to_file = aminoxyl.data.path,
    qValue = 2100
 )
#
## EPR spectrum simulation fit with "Nelder-Mead"
## optimization method with `check.fit.plot = FALSE`:
tempo.test.sim.fit.a <-
  eval_sim_EPR_isoFit(data.spectr.expr = aminoxyl.data,
    nu.GHz = 9.806769,
    lineG.content = 0.75,
    optim.method = "neldermead",
    nuclear.system.noA = list("14N",1),
    baseline.correct = "linear",
    optim.params.init =
      c(2.0056, # g-value
        4.8, # G Delta Bpp
        4.8, # L Delta Bpp
        0, # intercept (constant) lin. baseline
        0.018, # Sim. intensity multiply
        1e-6, # slope lin. baseline
        51), # A in MHz
    check.fit.plot = FALSE,
    msg.optim.progress = FALSE
  )
## OUTPUTS:
## best fit parameters and their names:
tempo.test.sim.fit.a$best.fit.params
#> [[1]]
#> [1]  2.0054115e+00  5.5457538e+00  5.1778472e+00  1.2517240e-05  1.6096458e-02
#> [6] -3.2940687e-09  5.2920610e+01
#> 
tempo.test.sim.fit.a$best.fit.par.names
#> [1] "g_iso"                  "DeltaBG_G"              "DeltaBL_G"             
#> [4] "const_BaselinCoeff"     "Intensity_MultiplCoeff" "lin_BaselinCoeff"      
#> [7] "A1_MHz"                
#
## spectrum plot with experimental spectrum,
## simulated one with the linear baseline fit
## and simulated one with the linear baseline
## fit subtracted:
tempo.test.sim.fit.a$plot

#
## minimum sum of residual squares:
tempo.test.sim.fit.a$min.rss
#> [[1]]
#> [1] 4.5708991e-08
#> 
#
## number of evaluations / iterations:
tempo.test.sim.fit.a$N.evals
#> [[1]]
#> [1] 512
#> 
#
## convergence, in this case it is represented
## by the integer code indicating the successful
## completion (it must be > 0):
tempo.test.sim.fit.a$N.converg
#> [[1]]
#> [1] 5
#> 
#
## preview of data frame including all EPR spectra:
head(tempo.test.sim.fit.a$df)
#>         B_G     Experiment    Simulation      Residuals Simulation_NoBasLin
#> 1 3332.7000 -1.7738564e-06 1.5419844e-06 -3.3158408e-06       2.8868374e-09
#> 2 3332.9005  1.2209461e-07 1.5413368e-06 -1.4192422e-06       2.8995391e-09
#> 3 3333.1009 -1.8403788e-07 1.5406860e-06 -1.7247238e-06       2.9090611e-09
#> 4 3333.3014 -7.1641412e-08 1.5400384e-06 -1.6116798e-06       2.9218797e-09
#> 5 3333.5019 -1.7361444e-06 1.5393877e-06 -3.2755321e-06       2.9315200e-09
#> 6 3333.7023 -5.1531169e-07 1.5387403e-06 -2.0540520e-06       2.9444570e-09
#
## present both (best) simulated as well as experimental
## epr spectra together by the `present_EPR_Sim_Spec()`,
## using the same data frame
present_EPR_Sim_Spec(
  data.spectr.expr = tempo.test.sim.fit.a$df,
  data.spectr.sim = tempo.test.sim.fit.a$df,
  Intensity.expr = "Experiment",
  Intensity.sim = "Simulation",
  Intensity.shift.ratio = NULL
) + plot_theme_NoY_ticks(legend.text =
      ggplot2::element_text(size = 13)
   )

#
## similar EPR spectrum simulation fit with "particle swarm"
## optimization algorithm and `check.fit.plot = TRUE` option
## as well as user defined bound constraints, including
## fixed A(1 x 14N) = 52.68 MHz:
tempo.test.sim.fit.b <-
  eval_sim_EPR_isoFit(data.spectr.expr = aminoxyl.data,
    nu.GHz = 9.806769,
    lineG.content = 0.75,
    optim.method = "pswarm",
    nuclear.system.noA = list("14N",1),
    baseline.correct = "constant",
    optim.params.init = c(2.0062,4.8,4.8,0,8e-3,52.68),
    optim.params.lower = c(2.0048,4.6,4.6,-1e-4,5e-3,52.68),
    optim.params.upper = c(2.0068,5.0,5.0,1e-4,1.5e-2,52.68),
    check.fit.plot = TRUE,
    eval.optim.progress = TRUE ## iterations, progress
  )
#> 
#> 
 EPR simulation parameters are currently being optimized by   PSWARM ;  method   1   of   1 ... 
#> S=14, K=6, p=0.359, w0=0.7213, w1=0.7213, c.p=1.193, c.g=1.193
#> v.max=NA, d=0.5658, vectorize=FALSE, hybrid=off
#> It 10: fitness=2.293e-08, swarm diam.=0.2021
#> It 20: fitness=1.611e-08, swarm diam.=0.3207
#> It 30: fitness=1.582e-08, swarm diam.=0.1247
#> Maximal number of function evaluations reached
#> 
#> 
 Done!  ( 100  %)    elapsed time  13.188  s 
## OUTPUTS:
## minimum sum of residual squares:
tempo.test.sim.fit.b$min.rss
#> [[1]]
#> [1] 1.5266705e-08
#> 
#
## check and compare the previous value
## by residual analysis (`ra`)
sum((tempo.test.sim.fit.b$ra$df$Residuals)^2)
#> [1] 1.5266705e-08
#
## number of evaluations / iterations:
tempo.test.sim.fit.b$N.evals
#> [[1]]
#>  function iteration  restarts 
#>       512        37         0 
#> 
#
## best fit parameters:
tempo.test.sim.fit.b$best.fit.params
#> [[1]]
#> [1]  2.0053629e+00  4.9758828e+00  4.8434993e+00 -4.9152324e-08  1.2819874e-02
#> [6]  5.2680000e+01
#> 
#
## "Pearson" correlation matrix of the EPR simulation fit:
tempo.test.sim.fit.b$cor.df()
#>             Experiment   Simulation    Residuals
#> Experiment 1.000000000  0.995554544  0.075536927
#> Simulation 0.995554544  1.000000000 -0.018716558
#> Residuals  0.075536927 -0.018716558  1.000000000
#
## visualization of the previous matrix:
tempo.test.sim.fit.b$cor.df() %>%
  corrplot::corrplot(addCoef.col = "#c2c2c2")

#
## quick simulation check by plotting the both
## simulated and the experimental EPR spectra
## together with the initial simulation
## and the residuals (differences between the
## experiment and the best fit)
tempo.test.sim.fit.b$plot

#
## simple residual density plot
## together with characteristic measures for residuals
## (in the named vector form)
tempo.test.sim.fit.b$ra$plot.histDens

tempo.test.sim.fit.b$ra$measures
#>            bias          median             mad              sd kurtosis.excess 
#>   4.8951818e-08  -8.2322720e-08   1.7489021e-06   3.1966667e-06   1.0946607e+01 
#>        skewness 
#>   8.5003902e-03 
#
## Akaike and Bayesian Criteria (AIC & BIC)
## + information about the residuals distribution
tempo.test.sim.fit.b$abic
#> $abic.vec
#> [1] -34541.023 -34503.906
#> 
#> $message
#> [1] "Information criteria evaluated using the"   
#> [2] "Student's t-distribution of residuals with" 
#> [3] "2.1 degrees of freedom. Additionally"       
#> [4] "supported by the Shapiro-Wilk as well as by"
#> [5] "the Kolmogorov-Smirnov tests."              
#> 
#
## residual & Q-Q plots for the proposed normal
## distribution of residuals and confidence level 99%
## (default: 95%/0.95)
tempo.test.sim.fit.b$ra$plot.rqq(confidence = 0.99)

#
## residual & Q-Q plots for the proposed Student's
## distribution of residuals with degrees of freedom
## df = 2.2 (see the "$message" right above)
tempo.test.sim.fit.b$ra$plot.rqq(
  residuals.distro = "t",
  df = 2.2
)

#
## fitting of the aminoxyl EPR spectrum
## by the combination of the 1. "Levenberg-Marquardt"
## and 2. "Nelder-Mead" algorithms
tempo.test.sim.fit.c <-
  eval_sim_EPR_isoFit(aminoxyl.data,
                      nu.GHz = 9.86769,
                      lineG.content = 0.5,
                      optim.method = c("levenmarq",
                                       "neldermead"),
                      nuclear.system.noA = list("14N",1),
                      baseline.correct = "constant",
                      optim.params.init = c(2.0060,
                                            4.8,
                                            4.8,
                                            0,
                                            7e-3,
                                            49),
                      check.fit.plot = FALSE
                    )
#> 
#> 
 EPR simulation parameters are currently being optimized by   LEVENMARQ ;  method   1   of   2 ... 
#> 
#> 
 Done!  ( 50  %)    elapsed time  0.868  s 
#> 
#> 
 EPR simulation parameters are currently being optimized by   NELDERMEAD ;  method   2   of   2 ... ... 
#> 
#> 
 Done!  ( 100  %)    elapsed time  13.24  s 
## OUTPUTS:
## best fit parameters for both procedures within a list:
tempo.test.sim.fit.c$best.fit.params
#> [[1]]
#> [1]  2.0060000e+00  5.7600000e+00  5.7600000e+00 -4.9940834e-10  6.4310899e-03
#> [6]  4.9000000e+01
#> 
#> [[2]]
#> [1]  2.0069998e+00  4.8414479e+00  3.8400101e+00 -1.7672999e-09  8.7499986e-03
#> [6]  5.3612524e+01
#> 
#
## list - system of interacting nuclei with the best/optimized
## hyperfine couplings in MHz
tempo.test.sim.fit.c$nuclear.system
#> [[1]]
#> [[1]][[1]]
#> [1] "14N"
#> 
#> [[1]][[2]]
#> [1] 1
#> 
#> [[1]][[3]]
#> [1] 53.612524
#> 
#> 
#
## compare the results with the example in the `readMAT_params_file`,
## corresponding to the best fit from `Easyspin`
#
## `N.converg` also consists of two components
## each corresponding to result of the individual
## optimization method where the "levenmarq" returns
## the sum of squares at each iteration, therefore the 1st
## component is vector and the 2nd one is integer code
## as already stated above:
tempo.test.sim.fit.c$N.converg
#> [[1]]
#> [1] 1.6573191e-06 1.5727024e-06 1.5529725e-06 1.5518805e-06 1.5518805e-06
#> 
#> [[2]]
#> [1] 5
#> 
#
## Akaike and Bayesian Criteria (AIC & BIC)
## + information about the residuals distribution
tempo.test.sim.fit.c$abic
#> $abic.vec
#> [1] -31704.731 -31667.614
#> 
#> $message
#> [1] "Information criteria evaluated using the"  
#> [2] "Cauchy distribution of residuals,"         
#> [3] "additionally supported by the Shapiro-Wilk"
#> [4] "test as well as by the Kolmogorov-Smirnov" 
#> [5] "tests."                                    
#> 


```
