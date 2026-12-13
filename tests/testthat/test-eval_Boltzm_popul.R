#
## ========================== Test for Boltzmann Population Eval. ============================
#
## load the table example from ORCA website
## (conformers of diclofenac analyzed by semiempirical XTB)
# https://www.faccts.de/docs/orca/6.1/tutorials/prop/goat.html
## table was copied and generated as a string vector using
## a `{datapasta}` R 📦 https://milesmcbain.github.io/datapasta/
table.vec <- c(
  "Conformer     Energy(kcal/mol)     Degen   %total   %cumul",
  "0     0.000          1      75.54      75.54",
  "1     0.976          1      14.56      90.10",
  "2     1.991          1       2.62      92.72",
  "3     2.028          1       2.46      95.18",
  "4     2.413          1       1.29      96.47",
  "5     2.572          1       0.98      97.45",
  "6     2.621          1       0.91      98.36",
  "7     2.799          1       0.67      99.03",
  "8     3.339          1       0.27      99.30",
  "9     3.420          1       0.24      99.53",
  "10     3.781          1       0.13      99.66",
  "11     3.827          1       0.12      99.78",
  "12     4.027          1       0.08      99.86",
  "13     4.373          1       0.05      99.91",
  "14     4.614          1       0.03      99.94",
  "15     4.624          1       0.03      99.97",
  "16     4.752          1       0.02     100.00",
  "17     5.951          1       0.00     100.00"
)
#
## convert the vector of strings into `data frame` setp-by-step
table.names <- strsplit(table.vec[1],split = "\\s+")
table.names <- table.names[[1]]
#
table.row.list <-
  lapply(table.vec[2:19], function(r) strsplit(r,split = "\\s+"))
#
table.row.num.list <-
  lapply(
    seq(table.row.list),
    function(r) {
      table.row.list[[r]][[1]] %>% as.numeric()
    }
  )
#
table.conforms <-
  as.data.frame(do.call(rbind, table.row.num.list))
#
colnames(table.conforms) <- table.names
#
test_that("Diclofenac conformer abundances conrresponds to those analyzed by ORCA. ", {
  #
  list.diclofenac.a <-
    eval_Boltzm_popul(
      energies = table.conforms$`Energy(kcal/mol)`,
      energy.unit = "kcal/mol"
    )
  #
  expect_equal(
    list.diclofenac.a$abundances,
    table.conforms$`%total`,
    tolerance = 0.01
  )
  #
  expect_equal(
    list.diclofenac.a$cum.abundances,
    table.conforms$`%cumul`,
    tolerance = 0.01
  )
  #
})
#
test_that("Generated energy vector names correspond to those of abundances. ",{
  #
  names.conf <-
    sapply(1:18,function(a) paste0("Conformer_",LETTERS[a]))
  #
  Energies <- table.conforms$`Energy(kcal/mol)`
  names(Energies) <- names.conf
  #
  list.diclofenac.b <-
    eval_Boltzm_popul(
      energies = Energies,
      energy.unit = "kcal/mol"
    )
  #
  expect_equal(names(list.diclofenac.b$abundances),names.conf)
  #
})
#
