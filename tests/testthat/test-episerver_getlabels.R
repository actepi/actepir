# tests/testthat/test-episerver_getlabels.R
#
# Offline tests for episerver_getlabels() and collect_withlabels(): where the
# table is, which label table the lbl_* arguments name, the table each column
# of a lazy query comes from, and the labels read through the labels lookup.
# Lazy tables are those of fake_lazy() (helper-lazy.R), and the connection's
# queries go to fake_browse_episerver() (helper-browse.R), so nothing here
# needs EpiServer. The live tests are in test-episerver_getlabels_live.R.

library(testthat)
library(actepir)

# Two tables that share a key and have two columns of one name, and labels
# for them: Sex has other codes in each, and APC still has a label for Ward,
# a column that only ED has
apc <- function() {
  fake_lazy("APC", columns = c("PatientID", "Sex", "AgeYrs", "Mode"))
}
ed <- function() {
  fake_lazy("ED", columns = c("PatientID", "sex", "Triage", "Mode", "Ward"))
}
join_labels <- function() {
  p <- function(table, column, type, code, text) {
    data.frame(TableSchema = "dbo", TableName = table, ColumnName = column,
               PropertyType = type, PropertyCode = code, PropertyText = text,
               PropertyTheme = NA_character_, PropertyThemeOrder = NA_integer_,
               stringsAsFactors = FALSE)
  }
  rbind(
    p("APC", "Ward", "VariableLabel", NA, "A column APC no longer has"),
    p("ED", "Sex", "VariableLabel", NA, "Sex in ED"),
    p("ED", "Sex", "ValueLabel", c("1", "2"), c("Female", "Male")),
    p("ED", "Triage", "VariableLabel", NA, "Triage category"),
    p("ED", "Mode", "VariableLabel", NA, "Mode of arrival")
  )
}

test_that("a lazy table's database, schema and name come from its query", {

  expect_equal(.lbl_table_path(fake_lazy("ACTGHSMYX")),
               c("Analysis", "dbo", "ACTGHSMYX"))
  expect_equal(.lbl_table_path(fake_lazy("APC", "stage", "HospitalAPC")),
               c("HospitalAPC", "stage", "APC"))
  expect_error(.lbl_table_path(list(lazy_query = list(x = data.frame()))),
               "does not match expected format", fixed = TRUE)

})

test_that("the lbl_* arguments name one label table, with the old defaults", {

  # None given: the lookup chooses
  expect_equal(.lbl_target(c("Analysis", "dbo", "APC")),
               list(db = "Analysis", schema = "dbo", table = "APC",
                    label = NULL))
  # A table's name alone is in Analysis.dbo
  expect_equal(.lbl_target("APC")[c("db", "schema", "table")],
               list(db = "Analysis", schema = "dbo", table = "APC"))
  # Any given: the others default to the table's database, ref and DataLabels
  expect_equal(.lbl_target(c("HospitalAPC", "dbo", "APC"),
                           lbl_table = "DataLabelsNew")$label,
               c(db = "HospitalAPC", schema = "ref", table = "DataLabelsNew"))
  expect_equal(.lbl_target(c("Analysis", "dbo", "APC"), lbl_schema = "dbo")$label,
               c(db = "Analysis", schema = "dbo", table = "DataLabels"))
  expect_equal(.lbl_target("APC", lbl_db = "HospitalAPC", lbl_schema = "dbo",
                           lbl_table = "DataLabelsNew")$label,
               c(db = "HospitalAPC", schema = "dbo", table = "DataLabelsNew"))
  expect_null(.lbl_target("APC", lbl_db = NA, lbl_table = NULL)$label)

})

test_that("episerver_getlabels() reads a lazy table's labels through its connection", {

  fake <- fake_browse_episerver()
  tb <- apc()
  local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    expect_identical(conn, tb$src$con)
    fake$query(statement)
  }, .package = "DBI")

  labels <- episerver_getlabels(tb)
  expect_equal(labels, .lbl_get(fake$query, "Analysis", "dbo", "APC"))
  # Every label of the table, whichever columns the query keeps
  expect_equal(episerver_getlabels(dplyr::select(tb, "AgeYrs")), labels)
  # As the label table writes the names, in whatever case the table has them
  expect_equal(episerver_getlabels(fake_lazy("APC", columns = c("SEX", "ageYrs"))),
               labels)
  # Once, when the query stacks rows of the table
  expect_equal(episerver_getlabels(dplyr::union_all(tb, dplyr::filter(tb, Sex == 1))),
               labels)

  # One label table named, with the default schema ref
  expect_equal(episerver_getlabels(tb, lbl_table = "DataLabels")$LabelName,
               c("Old sex label", "M"))
  expect_message(none <- episerver_getlabels(fake_lazy("Plain")),
                 "No label table of Analysis holds labels for dbo.Plain.",
                 fixed = TRUE)
  expect_equal(nrow(none), 0)

})

test_that("episerver_getlabels() connects for a table's name, and disconnects", {

  fake <- fake_browse_episerver()
  connected <- list()
  disconnected <- 0
  local_mocked_bindings(episerver_connect = function(...) {
    connected[[length(connected) + 1]] <<- list(...)
    "named connection"
  })
  local_mocked_bindings(
    dbGetQuery = function(conn, statement, ...) fake$query(statement),
    dbDisconnect = function(conn, ...) disconnected <<- disconnected + 1,
    .package = "DBI"
  )

  # Its name alone: the lookup, in Analysis.dbo
  expect_equal(episerver_getlabels("ED")$LabelName,
               c("Triage category", "Resuscitation", "Emergency"))
  expect_equal(disconnected, 1)
  # With one label table named, as before the lookup
  labels <- episerver_getlabels("APC", lbl_table = "DataLabels",
                                lbl_schema = "ref", lbl_db = "Analysis",
                                driver = "ODBC Driver 17 for SQL Server",
                                encrypt = "No")
  expect_equal(labels$LabelName, c("Old sex label", "M"))
  expect_equal(disconnected, 2)
  expect_equal(connected[[2]], list(driver = "ODBC Driver 17 for SQL Server",
                                    max_attempts = NULL, encrypt = "No"))

  expect_error(episerver_getlabels(), "requires argument 'dataset'")
  expect_error(episerver_getlabels(data.frame()), "do not resolve")

})

test_that("collect_withlabels() applies the labels of the table collected", {

  fake <- fake_browse_episerver()
  local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    fake$query(statement)
  }, .package = "DBI")
  local_mocked_bindings(collect = function(x, ...) {
    data.frame(Sex = c(1, 2, 9), AgeYrs = c(30, 40, 50))
  }, .package = "dplyr")

  data <- collect_withlabels(apc())
  expect_s3_class(data$Sex, "haven_labelled")
  expect_equal(attr(data$Sex, "labels"),
               c(Male = 1, Female = 2, "Not stated" = 9, Other = 10))
  expect_equal(attr(data$Sex, "label"), "Sex of the patient")
  expect_equal(attr(data$AgeYrs, "label"), "Age in years (<1 is 0)")
  expect_false(inherits(data$AgeYrs, "haven_labelled"))

})

test_that("each column of a lazy query is traced to its table's column", {

  origins <- function(tb) {
    d <- .lbl_columns(tb)
    d <- d[!is.na(d$Name), ]
    table <- sub("^Analysis[.]dbo[.]", "", gsub('[]["`]', "", d$Path))
    sort(paste0(d$Name, "=", table, ".", d$Column))
  }

  # A computed column stands for the one whose name it takes, if any
  expect_equal(
    origins(apc() |> dplyr::mutate(Sex = Sex + 1, Old = AgeYrs > 65) |>
              dplyr::select(id = PatientID, Sex, Old) |> dplyr::filter(Old)),
    sort(c("id=APC.PatientID", "Sex=APC.Sex"))
  )
  # Two names swapped
  expect_equal(origins(apc() |> dplyr::select(Sex = Mode, Mode = Sex)),
               sort(c("Sex=APC.Mode", "Mode=APC.Sex")))

  joined <- apc() |> dplyr::select(-AgeYrs) |>
    dplyr::left_join(ed(), by = "PatientID")
  expect_equal(origins(joined), sort(c(
    "PatientID=APC.PatientID", "Sex=APC.Sex", "Mode.x=APC.Mode", "sex=ED.sex",
    "Triage=ED.Triage", "Mode.y=ED.Mode", "Ward=ED.Ward"
  )))
  expect_equal(
    origins(joined |> dplyr::semi_join(ed(), by = "PatientID") |>
              dplyr::group_by(Triage) |>
              dplyr::summarise(n = dplyr::n(), Mode = max(Mode.y, na.rm = TRUE))),
    "Triage=ED.Triage"
  )
  # The key comes from the second table of a right join, and from both tables
  # of a full join
  few <- ed() |> dplyr::select(PatientID, Triage)
  expect_equal(
    origins(apc() |> dplyr::select(PatientID, Sex) |>
              dplyr::right_join(few, by = "PatientID")),
    sort(c("PatientID=ED.PatientID", "Sex=APC.Sex", "Triage=ED.Triage"))
  )
  expect_equal(
    origins(apc() |> dplyr::select(id = PatientID, Sex) |>
              dplyr::full_join(few, by = c(id = "PatientID"))),
    sort(c("id=APC.PatientID", "id=ED.PatientID", "Sex=APC.Sex",
           "Triage=ED.Triage"))
  )
  # Rows stacked: a column is traced only if it is the same in each part, as
  # pivot_longer() stacks different columns under one name
  expect_equal(
    origins(dplyr::union_all(
      apc() |> dplyr::select(Mode, value = Sex),
      ed() |> dplyr::select(Mode, value = Triage)
    )),
    sort(c("Mode=APC.Mode", "Mode=ED.Mode"))
  )

})

test_that("in a join, each column takes the labels of its own table", {

  fake <- fake_browse_episerver(rows = join_labels())
  local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    fake$query(statement)
  }, .package = "DBI")
  # The variable label of each column of the result that has one, by the
  # column's name, which a label matches in any case
  variables <- function(tb) {
    labels <- suppressMessages(episerver_getlabels(tb))
    labels <- labels[labels$LabelType == "Var", ]
    column <- match(tolower(labels$VarName), tolower(colnames(tb)))
    expect_equal(anyDuplicated(column, incomparables = NA), 0)
    labels <- stats::setNames(labels$LabelName, colnames(tb)[column])
    labels[!is.na(column)]
  }

  # Columns of both tables, with Sex, Mode and Ward in one, the other or both
  tb <- apc() |> dplyr::select(PatientID, AgeYrs) |>
    dplyr::left_join(ed(), by = "PatientID")
  expect_mapequal(variables(tb), c(
    AgeYrs = "Age in years (<1 is 0)", sex = "Sex in ED",
    Triage = "Triage category", Mode = "Mode of arrival"
  ))
  labels <- suppressMessages(episerver_getlabels(tb))
  expect_equal(labels$LabelName[labels$VarName == "Sex" & labels$LabelType == "Opt"],
               c("Female", "Male"))
  expect_equal(unique(labels$Dataset[labels$VarName == "Triage"]), "ED")

  # ED's label of Mode is not given to APC's column of that name, which has none
  expect_mapequal(
    variables(apc() |> dplyr::left_join(
      ed() |> dplyr::select(PatientID, Triage), by = "PatientID")),
    c(Sex = "Sex of the patient", AgeYrs = "Age in years (<1 is 0)",
      Triage = "Triage category")
  )
  # Under the names that the query gives them
  expect_mapequal(
    variables(apc() |> dplyr::select(PatientID, Sex) |> dplyr::inner_join(
      ed() |> dplyr::rename(Sex = sex, urgency = Triage), by = "PatientID")),
    c(Sex.x = "Sex of the patient", Sex.y = "Sex in ED",
      urgency = "Triage category", Mode = "Mode of arrival")
  )

  # APC's Sex and ED's sex match the same labels, so the first of them alone
  # takes labels, and only its own table's
  from <- function(tb) {
    labels <- suppressMessages(episerver_getlabels(tb))
    unique(labels$Dataset[tolower(labels$VarName) == "sex"])
  }
  tb <- dplyr::inner_join(apc(), ed(), by = "PatientID")
  expect_true(all(c("Sex", "sex") %in% colnames(tb)))
  expect_equal(from(tb), "APC")
  expect_equal(from(dplyr::relocate(tb, sex)), "ED")
  # The first does not take the other's when it has none
  expect_equal(from(dplyr::inner_join(
    fake_lazy("Plain", columns = c("PatientID", "SEX")), ed(), by = "PatientID"
  )), character())

})

test_that("a table that gives a query no labels is named in a message", {

  fake <- fake_browse_episerver()
  local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    fake$query(statement)
  }, .package = "DBI")
  plain <- fake_lazy("Plain", columns = c("PatientID", "x"))
  said <- "No label table of Analysis holds labels for dbo.Plain."

  expect_message(episerver_getlabels(dplyr::left_join(apc(), plain, by = "PatientID")),
                 said, fixed = TRUE)
  # Not when the query takes no column from it
  expect_no_message(episerver_getlabels(dplyr::semi_join(apc(), plain, by = "PatientID")))
  expect_no_message(episerver_getlabels(
    dplyr::left_join(apc(), plain, by = "PatientID") |> dplyr::select(-x)
  ))

})

test_that("a temporary table or an SQL query in a join has no labels", {

  fake <- fake_browse_episerver()
  local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    fake$query(statement)
  }, .package = "DBI")
  cohort <- fake_lazy("cohort", columns = c("PatientID", "Sex"))
  cohort$lazy_query <- dbplyr::lazy_base_query(
    dbplyr::as_table_path("#cohort", cohort$src$con), c("PatientID", "Sex"),
    class = "remote"
  )

  # The cohort's Sex is not APC's, so it takes no label from it
  tb <- cohort |> dplyr::left_join(apc() |> dplyr::select(PatientID, AgeYrs),
                                   by = "PatientID")
  labels <- episerver_getlabels(tb)
  expect_equal(labels$VarName, "AgeYrs")
  cohort$lazy_query <- dbplyr::lazy_base_query(
    dbplyr::sql("SELECT PatientID, Sex FROM cohort"), c("PatientID", "Sex"),
    class = "remote"
  )
  tb <- apc() |> dplyr::select(PatientID, AgeYrs) |>
    dplyr::left_join(cohort, by = "PatientID")
  expect_equal(episerver_getlabels(tb)$VarName, "AgeYrs")
  # Without a table on EpiServer, there is nowhere to look
  expect_error(episerver_getlabels(cohort), "does not match expected format",
               fixed = TRUE)

})

test_that("linked tables share their labels, the first table's first", {

  local_split_survey()
  tb <- suppressMessages(
    episerver_lazytable(dbplyr::simulate_mssql(), "Survey", linked = TRUE)
  )
  local_mocked_bindings(collect = function(x, ...) {
    data <- data.frame(ID = 1:3, sex = c(1, 2, 1), age = 30:32,
                       smoker = c(0, 1, NA), weight = 70:72, sleep = 6:8)
    data[colnames(x)]
  }, .package = "dplyr")
  label <- function(data) unlist(lapply(data, attr, "label", exact = TRUE))

  expect_no_message(data <- collect_withlabels(tb))
  expect_equal(label(data), c(
    ID = "Respondent",               # filed under Survey_2 alone
    sex = "Sex",                     # the main table's, not Survey_2's
    smoker = "Current smoker",       # Survey_2's, not Survey_10's
    weight = "Weight in kilograms"   # Survey_2's column, filed under Survey
  ))
  expect_equal(attr(data$sex, "labels"), c(Male = 1, Female = 2))
  expect_equal(attr(data$smoker, "labels"), c(No = 0, Yes = 1))

  # The same when the query keeps the linked table's columns alone
  expect_equal(label(collect_withlabels(dplyr::select(tb, weight, smoker))),
               c(weight = "Weight in kilograms", smoker = "Current smoker"))

  # No message for a linked table whose labels are all under the main table
  staged <- episerver_lazytable(dbplyr::simulate_mssql(), "Staged", linked = TRUE)
  expect_no_message(labels <- episerver_getlabels(staged))
  expect_equal(labels[c("VarName", "LabelName")],
               tibble::tibble(VarName = "staged", LabelName = "Staged column"))

})
