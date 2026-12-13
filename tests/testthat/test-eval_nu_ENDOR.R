#
## ------------------- Test for Nuclear Larmor/ENDOR Frequencies ------------------------
#
## compare frequencies (in MHz) for several nuclei and magnetic
## flux densities (in T), table from:
## https://casrai.org/guides/larmor-frequency
## table (in `.csv` form) copied and pasted as data frame
## using the `{datapasta}` R 📦 https://milesmcbain.github.io/datapasta/
larmor.data.frame <- data.frame(
  stringsAsFactors = FALSE,
  check.names = FALSE,
  Nucleus = c("1H", "2H", "13C", "19F", "23Na", "31P"),
  `γ/2π.(MHz/T)` = c(42.577478461,6.536,10.7084,40.078,
                     11.262,17.235),
  `Larmor.frequency.at.1.5.T.(MHz)` =
    c(63.87, 9.8, 16.06, 60.12, 16.89, 25.85),
  `Larmor.frequency.at.3.T.(MHz)` =
    c(127.73,19.61,32.13,120.23,33.79,51.7),
  `Larmor.frequency.at.7.T.(MHz)` =
    c(298.04,45.75,74.96,280.55,78.83,120.64),
  `Larmor.frequency.at.9.4.T.(MHz)` =
    c(400.23,61.44,100.66,376.73,105.86,162.01)
)
#
test_that("Abs. of Larmor frequencies for several nuclei and magnetic\nflux
          densities match those coming from data table. ", {
  #
  ## for 1.5 T in G
  larmor.eprscope1.5T <-
    eval_nu_ENDOR(
      nucle_us_i = larmor.data.frame$Nucleus,
      B.unit = "G",
      B.val = 1.5e+4
    ) %>% round(digits = 2) %>% abs()
  #
  ## for 3 T in mT
  larmor.eprscope3T <-
    eval_nu_ENDOR(
      nucle_us_i = larmor.data.frame$Nucleus,
      B.unit = "mT",
      B.val = 3e+3
    ) %>% round(digits = 2) %>% abs()
  #
  ## for 7 T in mT
  larmor.eprscope7T <-
    eval_nu_ENDOR(
      nucle_us_i = larmor.data.frame$Nucleus,
      B.unit = "mT",
      B.val = 7e+3
    ) %>% round(digits = 2) %>% abs()
  #
  ## for 9.4 T
  larmor.eprscope94T <-
    eval_nu_ENDOR(
      nucle_us_i = larmor.data.frame$Nucleus,
      B.unit = "T",
      B.val = 9.4
    ) %>% round(digits = 2) %>% abs()
  #
  ## comparison of all values/frequencies in MHz
  expect_equal(
    larmor.eprscope94T,
    larmor.data.frame$`Larmor.frequency.at.9.4.T.(MHz)`,
    tolerance = 0.15
  )
  #
  expect_equal(
    larmor.eprscope7T,
    larmor.data.frame$`Larmor.frequency.at.7.T.(MHz)`,
    tolerance = 0.15
  )
  #
  expect_equal(
    larmor.eprscope3T,
    larmor.data.frame$`Larmor.frequency.at.3.T.(MHz)`,
    tolerance = 0.15
  )
  #
  expect_equal(
    larmor.eprscope1.5T,
    larmor.data.frame$`Larmor.frequency.at.1.5.T.(MHz)`,
    tolerance = 0.15
  )
  #
})
