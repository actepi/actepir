# tests/testthat/test-episerver_lazytable_live.R
#
# Live tests for the linked tables that episerver_lazytable() and
# episerver_quickconnect() join. Each needs EpiServer and a SQL Server ODBC
# driver, as a lazy table connects through ODBC itself, and is skipped
# without them.

library(testthat)
library(actepir)

test_that("linked tables are joined 1:1 on the server, on a key in any case", {

  skip_if_no_episerver()
  skip_if_no_sqlserver_driver()

  con <- episerver_connect()
  withr::defer(DBI::dbDisconnect(con))

  # SQL Server's views of a database's objects stand in for a dataset split
  # across tables, as every database has them: a row for each object in
  # sys.objects, for each table and view in sys.tables and sys.views, which
  # repeat its columns and add their own, and for each column in sys.columns
  open <- function(view) episerver_lazytable(con, view, "sys")
  join <- function(views, key = "OBJECT_ID") {
    links <- data.frame(Key = key, Schema = "sys", Table = views)
    .linked_join(open("objects"), links, con, "Analysis", "sys.objects")
  }

  expect_message(tb <- join(c("tables", "views")), "sys.tables.name, ",
                 fixed = TRUE)
  expect_equal(colnames(tb), unique(c(colnames(open("objects")),
                                      colnames(open("tables")),
                                      colnames(open("views")))))
  # Every object once, with the columns of a table or view where it is one
  data <- tb |>
    dplyr::select(object_id, type, max_column_id_used, with_check_option) |>
    dplyr::collect()
  expect_setequal(data$object_id, dplyr::pull(open("objects"), "object_id"))
  expect_equal(anyDuplicated(data$object_id), 0)
  expect_equal(is.na(data$max_column_id_used), trimws(data$type) != "U")
  expect_equal(is.na(data$with_check_option), trimws(data$type) != "V")

  expect_error(join("columns"),
               "The key object_id repeats in the linked table sys.columns",
               fixed = TRUE)
  expect_error(join("no_such_view"),
               "The linked table sys.no_such_view of sys.objects could not be read",
               fixed = TRUE)
  expect_error(join("columns", key = "parent_object_id"),
               "of sys.objects is not a column of sys.columns", fixed = TRUE)

})

test_that("the linked tables that Analysis has load with their labels", {

  skip_if_no_episerver()
  skip_if_no_sqlserver_driver()

  con <- episerver_connect()
  withr::defer(DBI::dbDisconnect(con))
  query <- function(sql) DBI::dbGetQuery(con, sql)
  s <- query(.lbl_sql_sources("Analysis"))
  skip_if(!any(s$Layout == "properties"), "Analysis has no ref.DataProperties")
  # The first three tables of Analysis with Link rows
  mains <- query(
    "SELECT DISTINCT TOP (3) t.TABLE_SCHEMA AS SchemaName, t.TABLE_NAME AS TableName
     FROM [Analysis].INFORMATION_SCHEMA.TABLES t
     JOIN [Analysis].[ref].[DataProperties] p
       ON p.TableSchema COLLATE DATABASE_DEFAULT = t.TABLE_SCHEMA COLLATE DATABASE_DEFAULT
         AND p.TableName COLLATE DATABASE_DEFAULT = t.TABLE_NAME COLLATE DATABASE_DEFAULT
     WHERE p.PropertyType = N'Link' AND p.PropertyText <> ''
     ORDER BY t.TABLE_SCHEMA, t.TABLE_NAME"
  )
  skip_if(!nrow(mains), "No table of Analysis has a Link row")

  columns <- function(schema, table) {
    query(.browse_sql_columns("Analysis", schema, table))$col
  }
  rows <- function(tb) dplyr::pull(dplyr::count(tb), "n")
  for (i in seq_len(nrow(mains))) {
    schema <- mains$SchemaName[i]
    table <- mains$TableName[i]
    name <- paste(schema, table, sep = ".")
    links <- .lbl_links(.lbl_read(query, "Analysis", schema, table)$rows, schema)

    tb <- suppressMessages(episerver_lazytable(con, table, schema, linked = TRUE))
    # The main table's columns, then those that each linked table adds
    all <- c(columns(schema, table),
             unlist(Map(columns, links$Schema, links$Table)))
    expect_equal(tolower(colnames(tb)), unique(tolower(all)), label = name)
    expect_equal(rows(tb), rows(episerver_lazytable(con, table, schema)),
                 label = name)

    # Every column with a variable label under any of the tables has one, as
    # they are one dataset
    found <- suppressMessages(do.call(rbind, Map(function(schema, table) {
      .lbl_get(query, "Analysis", schema, table)
    }, c(schema, links$Schema), c(table, links$Table))))
    labelled <- tolower(found$VarName[found$LabelType == "Var"])
    data <- suppressMessages(collect_withlabels(utils::head(tb, 10)))
    expect_setequal(
      tolower(names(Filter(function(x) {
        !is.null(attr(x, "label", exact = TRUE))
      }, data))),
      intersect(labelled, tolower(colnames(tb)))
    )
  }

})
