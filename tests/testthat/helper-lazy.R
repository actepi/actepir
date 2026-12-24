# tests/testthat/helper-lazy.R
#
# Lazy tables on a simulated SQL Server, for tests of the functions that make
# them and that read their queries. dbplyr builds and renders their queries as
# for a table on EpiServer, but nothing runs them.

# A lazy table of db.schema.table with the columns given, as dbplyr makes it
# for a table on the server
fake_lazy <- function(table, schema = "dbo", db = "Analysis", columns = "x") {
  con <- dbplyr::simulate_mssql()
  path <- dbplyr::as_table_path(dbplyr::in_catalog(db, schema, table), con)
  tb <- dbplyr::lazy_frame(x = 1, con = con)
  tb$lazy_query <- dbplyr::lazy_base_query(path, columns, class = "remote")
  class(tb) <- c("tbl_sql", class(tb))
  tb
}

# Until the calling test ends, a server that holds a survey split across
# three tables, and tables whose links are wrong: dplyr::tbl() gives their
# lazy tables, and DBI::dbGetQuery() answers through fake_browse_episerver()
# with their label rows. dbo.Survey_4's key repeats. Returns the fake.
local_split_survey <- function(env = parent.frame()) {

  p <- function(table, column, type, code, text) {
    data.frame(TableSchema = "dbo", TableName = table, ColumnName = column,
               PropertyType = type, PropertyCode = code, PropertyText = text,
               PropertyTheme = NA_character_, PropertyThemeOrder = NA_integer_,
               stringsAsFactors = FALSE)
  }
  columns <- list(
    dbo.Survey     = c("ID", "sex", "age"),
    dbo.Survey_2   = c("id", "smoker", "Sex", "weight"),
    dbo.Survey_10  = c("ID", "sleep", "Smoker"),
    dbo.Survey_4   = c("ID", "steps"),
    stage.Survey_2 = c("ID", "staged"),
    dbo.Other      = c("PID", "x")
  )
  fake <- fake_browse_episerver(rows = rbind(
    # Out of order, and Survey_2 twice, with and without its schema
    p("Survey", "ID", "Link", c("10", "2", NA),
      c("Survey_10", "dbo.Survey_2", "survey_2")),
    p("Survey", "sex", "VariableLabel", NA, "Sex"),
    p("Survey", "sex", "ValueLabel", c("1", "2"), c("Male", "Female")),
    # The label of a linked table's column, filed under the main table
    p("Survey", "weight", "VariableLabel", NA, "Weight in kilograms"),
    p("Survey_2", "id", "VariableLabel", NA, "Respondent"),
    p("Survey_2", "Sex", "VariableLabel", NA, "Sex, repeated"),
    p("Survey_2", "smoker", "VariableLabel", NA, "Current smoker"),
    p("Survey_2", "smoker", "ValueLabel", c("1", "0"), c("Yes", "No")),
    p("Survey_10", "Smoker", "VariableLabel", NA, "Not the column joined"),
    p("Repeats", "ID", "Link", NA, "Survey_4"),
    p("Lost", "ID", "Link", NA, "Survey_5"),
    p("Keyless", "ID", "Link", NA, "Other"),
    p("Other", "ID", "Link", NA, "Survey_2"),
    p("Chained", c("ID", "smoker"), "Link", c("1", "2"),
      c("Survey_2", "Survey_10")),
    p("Staged", "ID", "Link", NA, "stage.Survey_2"),
    p("Staged", "staged", "VariableLabel", NA, "Staged column")
  ))
  for (t in c("Repeats", "Lost", "Keyless", "Chained", "Staged")) {
    columns[[paste0("dbo.", t)]] <- c("ID", "y")
  }

  testthat::local_mocked_bindings(tbl = function(src, from, ...) {
    path <- gsub('[]["`]', "", as.character(dbplyr::as_table_path(from, src)))
    parts <- strsplit(path, ".", fixed = TRUE)[[1]]
    i <- match(tolower(paste0(parts[2], ".", parts[3])), tolower(names(columns)))
    if (is.na(i)) stop("Invalid object name '", path, "'.")
    fake_lazy(parts[3], parts[2], parts[1], columns[[i]])
  }, .package = "dplyr", .env = env)
  testthat::local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    if (grepl("AS Repeats", statement, fixed = TRUE)) {
      repeats <- grepl("[Survey_4]", statement, fixed = TRUE)
      return(data.frame(Repeats = as.integer(repeats)))
    }
    fake$query(statement)
  }, .package = "DBI", .env = env)
  fake

}
