# A Comparison of the Experimental and Simulated Forms of EPR Spectra

Presenting experimental as well as simulated/fitted EPR spectra together
in one [ggplot2](https://ggplot2.tidyverse.org/) object. They are
visualized in two possible modes. Despite the fact that quite often two
spectra are compared in overlay mode, sometimes it is rather difficult
to figure out differences between the experimental and the simulated EPR
spectrum by such manner (the details can be "hidden" in overlays).
Therefore, there is also an option to offset the EPR simulated spectrum
underneath the experimental one, see argument `Intensity.shift.ratio`.
For better presentation, the maximum-minimum intensity difference, of
the simulated spectrum, is automatically scaled onto the experimental
one.

## Usage

``` r
present_EPR_Sim_Spec(
  data.spectr.expr,
  data.spectr.sim,
  B.unit = "G",
  Blim = NULL,
  Intensity.expr = "dIepr_over_dB",
  Intensity.sim = "dIeprSim_over_dB",
  Intensity.shift.ratio = 1.2,
  Intensity.sim.factor = 1,
  B.shift = 0,
  lineSpecs.form = "derivative",
  line.color.expr = "red",
  line.color.sim = "blue",
  line.width = 0.75,
  output.df = FALSE
)
```

## Arguments

- data.spectr.expr:

  Data frame object related to experimental spectrum, including the
  magnetic flux density (in `mT` or `G`) column, which can be labeled as
  `B_mT` in mT (or `B_G` in gauss), and the intensity column such as
  `dIepr_over_dB`, where the `index` column can be included as well. The
  same object (data frame) can be used for both `data.spectr.sim` and
  `data.spectr.expr` if all required variables/columns are present.

- data.spectr.sim:

  Data frame object related to experimental spectrum including the
  magnetic flux density (in `mT` or `G`) column, which can be labeled as
  `Bsim_mT` in mT (or `Bsim_G` in gauss), and the intensity column such
  as `dIeprSim_over_dB`. These column names are acquired automatically
  if function like the
  [`readEPR_Sim_Spec`](https://jatanrt.github.io/eprscope/reference/readEPR_Sim_Spec.md)
  or the
  [`eval_sim_EPR_iso`](https://jatanrt.github.io/eprscope/reference/eval_sim_EPR_iso.md)
  is used to get the simulated spectrum data in ASCII. The same object
  (data frame) can be used for both `data.spectr.sim` and
  `data.spectr.expr` if all required variables/columns are present.

- B.unit:

  Character string, pointing to unit of magnetic flux density (coming
  from the original datasets) which is to be presented on \\B\\-axis of
  the EPR spectrum. Strings like `"G"` (\`Gauss\`) (**default**) or
  `"mT"` (\`millitesla\`) can be used.

- Blim:

  Numeric vector, magnetic flux density in `mT`/`G` corresponding to
  lower and upper visual limit of the selected \\B\\-region, such as
  `Blim = c(3495.4,3595.4)`. **Default**: `Blim = NULL` (corresponding
  to the entire \\B\\-range of both EPR spectra).

- Intensity.expr:

  Character string, referring to intensity column name if other than
  `dIepr_over_dB` name/label is used (e.g. for integrated spectra),
  **default**: `Intesity = "dIepr_over_dB"`.

- Intensity.sim:

  Character string, referring to intensity column name of the simulated
  spectrum if other than `dIeprSim_over_dB` name/label is used (e.g. for
  integrated spectra), **default**: `Intesity = "dIeprSim_over_dB"`,
  which is automatically set if the
  [`readEPR_Sim_Spec`](https://jatanrt.github.io/eprscope/reference/readEPR_Sim_Spec.md)
  function is used to read the spectrum in ASCII.

- Intensity.shift.ratio:

  Numeric (**CANNOT BE `0`**), showing how 'far' is the simulated EPR
  spectrum presented underneath the experimental one. The lower the
  ratio, the 'deeper' the simulated spectrum offset, **default**:
  `Intensity.shift.ratio = 1.2`, other common values : `0.6`,`0.8`,
  `1.2`,`1.1`. If the `Intensity.shift.ratio = NULL`, BOTH SPECTRA ARE
  PRESENTED IN OVERLAY MODE !

- Intensity.sim.factor:

  Numeric value \\\leq 1\\, corresponding to multiplication of
  normalized intensity of the simulated spectrum in order to present the
  sim. spectrum with a lower intensity than that of the normalized one,
  i.e. the presented simulated spectrum intensity is not normalized on
  the experiment. **Default**: `Intensity.factor = 1` (normalized
  intensity is presented). If e.g. `Intensity.factor = 0.5`, the
  simulated spectrum intensity is presented as a half of the
  experimental one, however the normalized sim. intensity is still
  available as a variable/column within the returned data frame (`df`,
  see the `Value`) and the actual/updated simulated intensity
  corresponds to `df[[Intensity.sim]]` variable/column.

- B.shift:

  Numeric, difference between the \\B\_{center}\\ of simulated and
  experimental spectrum, that can be caused by switching ON the
  Teslameter. It refers to simulated spectrum, **default**:
  `B.shift = 0` (**NOTE**: It depends on the `B` parameter. If
  `B.unit = "mT"` =\> `B.shift` must be in `mT`, or if `B.unit = "G"`
  then `B.shift` must be in `G`).

- lineSpecs.form:

  Character string, describing either `"derivative"` (**default**) or
  `"integrated"` (i.e. `"absorption"` or sigmoid-integrated, which can
  be used as well) line form of the analyzed EPR spectrum/data.

- line.color.expr:

  Character string, line color to plot simple EPR spectrum. All
  `ggplot2` compatible colors are allowed (see also
  [`plot_EPR_Specs`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs.md)),
  **default**: `line.color = "red"`, should be different from
  `line.color.sim`.

- line.color.sim:

  Character string, line color to plot simple EPR spectrum. All
  `ggplot2` compatible colors are allowed, **default**:
  `line.color = "blue"`, should be different from `line.color.expr`.

- line.width:

  Numeric, linewidth of the plot line in `mm`, **default**:
  `line.width = 0.75`.

- output.df:

  Logical, whether the data frame, corresponding to graphic spectra
  comparison (this actually corresponds to merging of the
  above-mentioned data frames by
  [`dplyr::bind_cols`](https://dplyr.tidyverse.org/reference/bind_rows.html))
  should be returned as well (`output.df = TRUE`). In such case, the
  output is `list` containing plot (`list$plot`) as well as the data
  frame (`list$df`). However, the **default** is `output.df = FALSE`,
  i.e. only graphical representation is shown.

## Value

Plot object of the experimental and the simulated EPR (in derivative or
integrated form) spectrum or `list` consisting of `plot` and the
corresponding data frame `df`. Any output plot corresponds to simple
`ggplot2` object and can be combined with a desired `theme` (e.g. with
[`plot_theme_NoY_ticks`](https://jatanrt.github.io/eprscope/reference/plot_theme_NoY_ticks.md),
see also `Examples`).

## See also

Other Visualizations and Graphics:
[`draw_molecule_by_rcdk()`](https://jatanrt.github.io/eprscope/reference/draw_molecule_by_rcdk.md),
[`plot_EPR_Specs()`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs.md),
[`plot_EPR_Specs2D_interact()`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs2D_interact.md),
[`plot_EPR_Specs3D_interact()`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs3D_interact.md),
[`plot_EPR_Specs_integ()`](https://jatanrt.github.io/eprscope/reference/plot_EPR_Specs_integ.md),
[`plot_EPR_present_interact()`](https://jatanrt.github.io/eprscope/reference/plot_EPR_present_interact.md),
[`plot_labels_xyz()`](https://jatanrt.github.io/eprscope/reference/plot_labels_xyz.md),
[`plot_layout2D_interact()`](https://jatanrt.github.io/eprscope/reference/plot_layout2D_interact.md),
[`plot_theme_In_ticks()`](https://jatanrt.github.io/eprscope/reference/plot_theme_In_ticks.md),
[`plot_theme_NoY_ticks()`](https://jatanrt.github.io/eprscope/reference/plot_theme_NoY_ticks.md),
[`plot_theme_Out_ticks()`](https://jatanrt.github.io/eprscope/reference/plot_theme_Out_ticks.md)

## Examples

``` r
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
## comparison of both spectra
## by the simulated spectrum offset
## and narrower B-range
present_EPR_Sim_Spec(
  data.spectr.expr = data.spectrum.expr,
  data.spectr.sim = data.spectrum.sim$df,
  Blim = c(3450,3550)
) + plot_theme_NoY_ticks(legend.text =
           ggplot2::element_text(size = 13)
           )

#
## comparison of both spectra
## in overlay mode
present_EPR_Sim_Spec(
  data.spectr.expr = data.spectrum.expr,
  data.spectr.sim = data.spectrum.sim$df,
  Intensity.shift.ratio = NULL,
) + plot_theme_NoY_ticks(legend.text =
           ggplot2::element_text(size = 13)
           )

#
## comparison of both spectra
## in overlay mode with intensity factor
## smaller than 1
present_EPR_Sim_Spec(
  data.spectr.expr = data.spectrum.expr,
  data.spectr.sim = data.spectrum.sim$df,
  Intensity.sim.factor = 0.54,
  Intensity.shift.ratio = NULL,
) + plot_theme_NoY_ticks(legend.text =
           ggplot2::element_text(size = 13)
           )

#
## returned simulated (+ fitted) TMPD radical
## cation spectrum by MATLAB-EasySpin,
## loading simulation parameters
path.mat.tmpd.easyspin <-
  load_data_example(file =
    "TMPD_specelchem_accu_b.mat")
#
## generating data frame using
## the `.mat` file
df.sim.tmpd.easyspin <-
  data.frame(
    Bsim_G = readMAT_params_file(
      path.mat.tmpd.easyspin,
      str.var = "B"
    ),
    dIeprSim_over_dB = readMAT_params_file(
      path.mat.tmpd.easyspin,
      str.var = "fit1",
      field.var = "fit"
    )
  ) %>% dplyr::mutate(Bsim_mT = Bsim_G * 0.1)
#
## comparison of EasySpin simulated/fitted
## and experimental spectrum
present.easyspin <- present_EPR_Sim_Spec(
  data.spectr.expr = data.spectrum.expr,
  data.spectr.sim = df.sim.tmpd.easyspin,
  Blim = c(3450,3550),
  output.df = TRUE
)
#
## corresponding plot
present.easyspin$plot +
  ggplot2::labs(title = "EasySpin EPR Spectrum Fit") +
  plot_theme_NoY_ticks(legend.text =
           ggplot2::element_text(size = 13)
           )

#
## preview of the corresponding data frame
head(present.easyspin$df)
#>    Bsim_G       B_G dIeprSim_over_dB dIepr_over_dB Norm_dIeprSim_over_dB
#> 1 3450.02 3450.0200       -36.066902   193.0129286            -70575.338
#> 2 3450.07 3450.0701       -49.215254    72.3140670            -70587.693
#> 3 3450.12 3450.1201       -57.745662    39.9360670            -70595.709
#> 4 3450.17 3450.1699       -61.348076    22.6754933            -70599.094
#> 5 3450.22 3450.2200       -60.422857    -6.3619347            -70598.225
#> 6 3450.27 3450.2700       -55.887019   -60.6279330            -70593.962
#
## parameters for the EasySpin
## simulated/fitted EPR spectrum
data.sim.tmpd.easyspin <-
  readMAT_params_file(
    path.mat.tmpd.easyspin,
    str.var = "fit1"
  )
#
data.sim.tmpd.easyspin$pfit.full
#> [1]  2.003005686 19.528664889  5.495946669 19.541467190  0.034971964
#> [6]  0.015990064
#
## differences between As (in MHz) and gs
## (EasySpin - eprscope)
## diff(g-value)
abs(
  data.sim.tmpd.easyspin$pfit.full[1] -
  2.00304
)
#> [1] 3.4314105e-05
#
## diff(A(2 x 14N, MHz))
abs(
  data.sim.tmpd.easyspin$pfit.full[2] -
  19.625
)
#> [1] 0.096335111
#
## diff(A(4 x 1H, MHz))
abs(
  data.sim.tmpd.easyspin$pfit.full[3] -
  5.496
)
#> [1] 5.3331205e-05
#
## diff(A(12 x 1H, MHz))
abs(
  data.sim.tmpd.easyspin$pfit.full[4] -
  19.496
)
#> [1] 0.04546719

```
