# library(OKplan)
library(NVIdb)
library(testthat)

test_that("write_ok_selection_list", {

  td <- tempdir()

  # Make example data
  x <- as.data.frame(cbind("ok_aar" = 2021, "rapport" = "Brucellose hos geit, utvalgsliste",
                           "mt_avdelingnr" = "M21150", "mt_avdeling" = "Romerike",
                           "mt_seksjonnr" = "M21000", "mt_seksjon" = "Region Stor-Oslo",
                           "eier_lokalitetnr" = "30303030", "orgnr" = "999999999", "eier_lokalitet" = "XXX XXXXX",
                           "postnr" = "0468", "poststed" = "OSLO", "ant_prover" = 26))
  # Probably first makes a matrix, therefore "Antall pr\u00F8ver" is character.
  x$ant_prover <- as.numeric(x$ant_prover)

  write_ok_selection_list(data = x,
                          sheet = "ok_test_data",
                          filename = "oktest.xlsx",
                          filepath = td,
                          calculate_sum = TRUE,
                          dbsource = "ok_avlsgris")

  expect_true(checkmate::check_file_exists(file.path(td, "oktest.xlsx")))

  expect_identical(openxlsx::getSheetNames(file.path(td, "oktest.xlsx")),
                   "ok_test_data")

  y <- openxlsx::read.xlsx(xlsxFile = file.path(td, "oktest.xlsx"))
  expect_identical(colnames(y),
                   c("\u00C5r", "Rapport", "MT.avdelingsnr", "MT.avdeling",
                     "MT.seksjonnr", "MT.seksjon", "Produsentnr",
                     "Foretaksnr", "Virksomhet", "Postnr", "Poststed",
                     "Antall.blodpr\u00F8ver"))
  expect_identical(y[2, "Antall.blodpr\u00F8ver"], "26")
  expect_identical(y[3, 1], paste("Datauttrekket er gjort", format(Sys.Date(), "%d/%m/%Y")))

})

test_that("write_ok_selection_list, column_standards is list", {

  td <- tempdir()

  # Make example data
  x <- as.data.frame(cbind("ok_aar" = 2021, "rapport" = "Brucellose hos geit, utvalgsliste",
                           "mt_avdelingnr" = "M21150", "mt_avdeling" = "Romerike",
                           "mt_seksjonnr" = "M21000", "mt_seksjon" = "Region Stor-Oslo",
                           "eier_lokalitetnr" = "30303030", "orgnr" = "999999999", "eier_lokalitet" = "XXX XXXXX",
                           "postnr" = "0468", "poststed" = "OSLO", "ant_prover" = 26))
  # Probably first makes a matrix, therefore "Antall pr\u00F8ver" is character.
  x$ant_prover <- as.numeric(x$ant_prover)

  write_ok_selection_list(data = x,
                          sheet = "ok_test_data",
                          filename = "oktest.xlsx",
                          filepath = td,
                          column_standards =
                            list("colname" = c("ok_aar", "rapport", "mt_avdelingnr", "mt_avdeling",
                                               "mt_seksjonnr", "mt_seksjon", "eier_lokalitetnr",
                                               "orgnr", "eier_lokalitet",
                                               "postnr", "poststed",
                                               "ant_prover"),
                                 "collabel" = c("\u00C5r", "Rapport", "MT avdelingsnr", "MT avdeling", "MT seksjonnr",
                                                "MT seksjon", "Produsentnr", "Foretaksnr", "Virksomhet", "Postnr", "Poststed",
                                                "Antall pr\u00F8ver"),
                                 "colwidth" = c(5, 9, 12.5, 16, 13, 30, 12, 12, 30, 8, 15, 8.5)),
                          calculate_sum = TRUE,
                          dbsource = "geit_brucella_utvalg")

  expect_true(checkmate::check_file_exists(paste0(td, "/oktest.xlsx")))

  expect_identical(openxlsx::getSheetNames(paste0(td, "/oktest.xlsx")),
                   "ok_test_data")
  y <- openxlsx::read.xlsx(xlsxFile = file.path(td, "oktest.xlsx"))
  expect_identical(colnames(y),
                   c("\u00C5r", "Rapport", "MT.avdelingsnr", "MT.avdeling",
                     "MT.seksjonnr", "MT.seksjon", "Produsentnr",
                     "Foretaksnr", "Virksomhet", "Postnr", "Poststed",
                     "Antall.pr\u00F8ver"))
  expect_identical(y[2, "Antall.pr\u00F8ver"], "26")
  expect_identical(y[3, 1], paste("Datauttrekket er gjort", format(Sys.Date(), "%d/%m/%Y")))

})

test_that("write_ok_selection_list, column_standards is file", {

  td <- tempdir()

  # Make example data
  x <- as.data.frame(cbind("ok_aar" = 2021, "rapport" = "Brucellose hos geit, utvalgsliste",
                           "mt_avdelingnr" = "M21150", "mt_avdeling" = "Romerike",
                           "mt_seksjonnr" = "M21000", "mt_seksjon" = "Region Stor-Oslo",
                           "eier_lokalitetnr" = "30303030", "orgnr" = "999999999", "eier_lokalitet" = "XXX XXXXX",
                           "postnr" = "0468", "poststed" = "OSLO", "ant_prover" = 26))
  # Probably first makes a matrix, therefore "Antall pr\u00F8ver" is character.
  x$ant_prover <- as.numeric(x$ant_prover)

  write_ok_selection_list(data = x,
                          sheet = "ok_test_data",
                          filename = "oktest.xlsx",
                          filepath = td,
                          column_standards = file.path(NVIdb::set_dir_NVI("programmeringR", slash = FALSE),
                                                       "standardization", "colnames", "OK_column_standards.csv"),
                          calculate_sum = TRUE,
                          dbsource = "ok_avlsgris")

  expect_true(checkmate::check_file_exists(paste0(td, "/oktest.xlsx")))

  expect_identical(openxlsx::getSheetNames(paste0(td, "/oktest.xlsx")),
                   "ok_test_data")
  y <- openxlsx::read.xlsx(xlsxFile = file.path(td, "oktest.xlsx"))
  expect_identical(colnames(y),
                   c("\u00C5r", "Rapport", "MT.avdelingsnr", "MT.avdeling",
                     "MT.seksjonnr", "MT.seksjon", "Produsentnr",
                     "Foretaksnr", "Virksomhet", "Postnr", "Poststed",
                     "Antall.blodpr\u00F8ver"))
  expect_identical(y[2, "Antall.blodpr\u00F8ver"], "26")
  expect_identical(y[3, 1], paste("Datauttrekket er gjort", format(Sys.Date(), "%d/%m/%Y")))

})

test_that("write_ok_selection_list, write to csv", {

  td <- tempdir()

  # Make example data
  x <- data.frame(list("ok_aar" = 2027, "ok_programkode" = "1010101", "rapport" = "Brucellose hos smafe",
                           "komnr" = "0301", "kommune" = "Oslo",
                           "eier_lokalitetnr" = "3030303030", "orgnr" = "999999999", "eier_lokalitet" = "XXX XXXXX",
                           "postnr" = "0468", "poststed" = "OSLO",
                       "annen_aktorrolle" = NA, "annen_aktortype" = NA, "annen_aktornr" = NA, "annen_aktor" = NA,
                           "ant_prover" = 26, "status" = "Selektert", "prioritet_av_reserve" = NA))

  write_ok_selection_list(data = x,
                          sheet = "ok_test_data",
                          filename = "oktest.xlsx",
                          filepath = td,
                          file_type = "csv",
                          dbsource = "mt_herd_standard_csv")

  expect_true(checkmate::check_file_exists(file.path(td, "oktest.csv")))

  y <- read.csv2(file = file.path(td, "oktest.csv"))
  expect_identical(colnames(y),
                   c("ok_aar", "MT_programID", "rapport", "kommunenr", "kommune",
                   "produsentnr", "foretaksnr", "virksomhet", "postnr", "poststed",
                   "annen_aktorrolle", "annen_aktortype", "annen_aktornr", "annen_aktor",
                   "art", "provemateriale", "antall_prover", "status", "prioritet_av_reserve"))
  expect_identical(y[2, "Antall.blodpr\u00F8ver"], "26")

})


test_that("Errors for write_ok_selection_list", {
  td <- tempdir()

  # Make example data
  x <- as.data.frame(cbind("ok_aar" = 2021, "rapport" = "Brucellose hos geit, utvalgsliste",
                           "mt_regionnr" = "M21000", "mt_ region" = "Region Stor-Oslo",
                           "mt_avdelingnr" = "M21150", "mt_avdeling" = "Romerike",
                           "eier_lokalitetnr" = "30303030", "eier_lokalitet" = "XXX XXXXX",
                           "postnr" = "0468", "poststed" = "OSLO", "ant_prover" = 26))
  # Probably first makes a matrix, therefore "Antall pr\u00F8ver" is character.
  x$ant_prover <- as.numeric(x$ant_prover)


  # x is not a data frame
  expect_error(write_ok_selection_list(data = "x",
                                       sheet = "avlsgris",
                                       filename = "oktest.xlsx",
                                       filepath = td,
                                       calculate_sum = TRUE,
                                       dbsource = "ok_avlsgris"),
               regexp = "Variable \'data\': Must be of type \'data.frame\'")

  # Wrong sheet name
  expect_error(write_ok_selection_list(data = x,
                                       sheet = "",
                                       filename = "oktest.xlsx",
                                       filepath = td,
                                       calculate_sum = TRUE,
                                       dbsource = "ok_avlsgris"),
               regexp = "Variable \'sheet\': All elements must have at least 1 characters")

  # Wrong path
  expect_error(write_ok_selection_list(data = x,
                                       sheet = "avlsgris",
                                       filename = "oktest.xlsx",
                                       filepath = paste0(td, "/wrongpath"),
                                       calculate_sum = TRUE,
                                       dbsource = "ok_avlsgris"),
               regexp = "Variable \'filepath\': Directory")

  # Wrong dbsource
  expect_error(write_ok_selection_list(data = x,
                                       sheet = "avlsgris",
                                       filename = "oktest.xlsx",
                                       filepath = td,
                                       calculate_sum = TRUE,
                                       dbsource = "x_avlsgris"),
               regexp = "Variable \'dbsource\': Must be element of set")

})
