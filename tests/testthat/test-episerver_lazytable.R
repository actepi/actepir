# tests/testthat/test-episerver_lazytable.R
#
# Offline tests for episerver_lazytable() and episerver_quickconnect(): the
# linked tables that linked = TRUE joins, on a simulated SQL Server that holds
# a survey split across three tables (local_split_survey(), helper-lazy.R).
# The live tests are in test-episerver_lazytable_live.R.

library(testthat)
library(actepir)

# The tables a lazy table reads, in order
tables_of <- function(tb) {
  sub("^Analysis[.]", "", gsub('[]["`]', "", unique(.lbl_columns(tb)$Path)))
}

test_that("linked = TRUE joins the linked tables in the order of their numbers", {

  fake <- local_split_survey()
  con <- dbplyr::simulate_mssql()

  tb <- suppressMessages(episerver_lazytable(con, "Survey", linked = TRUE))
  # Survey_2 (2) before Survey_10 (10), once although it has two Link rows
  expect_equal(tables_of(tb), c("dbo.Survey", "dbo.Survey_2", "dbo.Survey_10"))
  expect_equal(colnames(tb), c("ID", "sex", "age", "smoker", "weight", "sleep"))

  # Left joins on the server, on the key as each table names it
  sql <- gsub('[]["`]', "", gsub("\\s+", " ", dbplyr::sql_render(tb)))
  expect_match(sql, paste("FROM Analysis.dbo.Survey",
                          "LEFT JOIN Analysis.dbo.Survey_2 ON \\(Survey.ID = Survey_2.id\\)",
                          "LEFT JOIN Analysis.dbo.Survey_10 ON \\(Survey.ID = Survey_10.ID\\)"))
  # Value labels, which can be many, are not read for the links
  expect_false(any(grepl("PropertyType IN (N'ValueLabel')", fake$calls(),
                         fixed = TRUE)))

})

test_that("a column that an earlier table has is left out, with a message", {

  local_split_survey()
  expect_message(
    tb <- episerver_lazytable(dbplyr::simulate_mssql(), "Survey", linked = TRUE),
    paste("Columns left out because an earlier table has a column of the same",
          "name: dbo.Survey_2.Sex, dbo.Survey_10.Smoker."),
    fixed = TRUE
  )
  columns <- .lbl_columns(tb)
  columns <- columns[grepl("Survey_2\\W*$", columns$Path) & !is.na(columns$Name), ]
  expect_equal(columns$Column, c("smoker", "weight"))

})

test_that("a linked table can be in another schema", {

  local_split_survey()
  tb <- episerver_lazytable(dbplyr::simulate_mssql(), "Staged", linked = TRUE)
  expect_equal(tables_of(tb), c("dbo.Staged", "stage.Survey_2"))
  expect_equal(colnames(tb), c("ID", "y", "staged"))

})

test_that("a link that cannot be joined 1:1 stops with the table's name", {

  local_split_survey()
  join <- function(table) {
    episerver_lazytable(dbplyr::simulate_mssql(), table, linked = TRUE)
  }
  expect_error(join("Repeats"),
               paste("The key ID repeats in the linked table dbo.Survey_4, so",
                     "joining it would repeat rows of dbo.Repeats."),
               fixed = TRUE)
  expect_error(join("Lost"),
               paste("The linked table dbo.Survey_5 of dbo.Lost could not be",
                     "read: Invalid object name"), fixed = TRUE)
  expect_error(join("Keyless"),
               paste("The key ID of the linked table dbo.Other of dbo.Keyless",
                     "is not a column of dbo.Other."), fixed = TRUE)
  expect_error(join("Other"),
               paste("The key ID of the linked table dbo.Survey_2 of dbo.Other",
                     "is not a column of dbo.Other."), fixed = TRUE)
  # A key must be in the main table, not in another linked table
  expect_error(join("Chained"),
               paste("The key smoker of the linked table dbo.Survey_10 of",
                     "dbo.Chained is not a column of dbo.Chained."), fixed = TRUE)

})

test_that("a table without linked tables is given alone, with a message", {

  local_split_survey()
  expect_message(
    tb <- episerver_lazytable(dbplyr::simulate_mssql(), "Survey_2", linked = TRUE),
    "dbo.Survey_2 has no linked tables.", fixed = TRUE
  )
  expect_equal(colnames(tb), c("id", "smoker", "Sex", "weight"))

})

test_that("without linked, the table alone is read and no labels are", {

  fake <- local_split_survey()
  tb <- episerver_lazytable(dbplyr::simulate_mssql(), "Survey")
  expect_equal(tables_of(tb), "dbo.Survey")
  expect_length(fake$calls(), 0)

})

test_that("episerver_quickconnect() joins the linked tables on its connection", {

  local_split_survey()
  connected <- NULL
  local_mocked_bindings(episerver_connect = function(...) {
    connected <<- list(...)
    dbplyr::simulate_mssql()
  })

  tb <- suppressMessages(episerver_quickconnect("Survey", linked = TRUE,
                                                encrypt = "No"))
  expect_equal(tables_of(tb), c("dbo.Survey", "dbo.Survey_2", "dbo.Survey_10"))
  # linked is not passed to the connection
  expect_equal(connected, list(driver = NULL, max_attempts = NULL, encrypt = "No"))
  expect_equal(tables_of(episerver_quickconnect("Survey")), "dbo.Survey")

})

test_that("the check of a key asks for one value that repeats", {

  sql <- gsub("\\s+", " ", .linked_sql_repeats("Analysis", "dbo", "T 2", "a]b"))
  expect_equal(sql, paste(
    "SELECT COUNT(*) AS Repeats FROM (SELECT TOP (1) [a]]b] AS LinkKey",
    "FROM [Analysis].[dbo].[T 2] WHERE [a]]b] IS NOT NULL GROUP BY [a]]b]",
    "HAVING COUNT(*) > 1) d"
  ))

})
