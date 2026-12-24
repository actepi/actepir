#' Download labels from EpiServer for a given dataset
#'
#' This function will allow the user to download the variable and value labels of a table on EpiServer, from the label tables of its database, as the Dataset Browser finds them.  The function will always search EpiServer and cannot be used for other servers of file locations.
#'
#' By default the labels come from the first label table of the table's database that holds rows for it: `ref.DataProperties`, then tables named `DataLabels`, then `DataLabelsNew`, then others whose name holds DataLabels, each in the `ref` schema before others (see [episerver_browse()]). A table therefore keeps its labels while they move from `ref.DataLabels` to `ref.DataProperties`.
#'
#' For a lazy table that joins several tables, or that renames columns, each label is given the name that the query gives its column, so that each column takes the labels of the table it comes from. A table and its linked tables count as one dataset, as in the Stata command sqldta: a label filed under any of them applies to the column of its name, that of the first table first. Names match in any case, so when the names of two columns of the query differ only in case, the first alone takes labels.
#'
#' Giving any of `lbl_table`, `lbl_schema` and `lbl_db` reads the labels from that one label table instead, in either layout. Almost all non-administrative users will not need to use the lbl_* arguments.
#'
#' Rows from `ref.DataProperties` are returned in the layout of `DataLabels`. Only variable labels and value labels are returned; notes, display formats, dataset labels and linked tables are not. Codes and labels are trimmed of spaces, label types are read in any case, and only the first label of a column, or of a column's code, is kept. A message says when no label table holds labels for a table.
#'
#' @param dataset The table whose labels are wanted: a lazy table from EpiServer, such as one from \code{\link{episerver_quickconnect}} or \code{\link{episerver_lazytable}}, or the name of a table in `Analysis.dbo`, as character.  Mandatory.
#' @param lbl_table The name of one label table to read the labels from, in place of the label table chosen automatically. Argument should be
#'   supplied as character. If not supplied while `lbl_schema` or `lbl_db` is, will default to `DataLabels`.
#' @param lbl_schema The schema of one label table to read the labels from. Argument should be
#'   supplied as character. If not supplied while `lbl_table` or `lbl_db` is, will default to `ref`.
#' @param lbl_db The database of one label table to read the labels from. Argument should be
#'   supplied as character. If not supplied while `lbl_table` or `lbl_schema` is, will default to the table's database.
#' @param driver Character string or \code{NULL}. ODBC driver to use for the connection.
#'   If \code{NULL} (default), the function will automatically select the appropriate
#'   driver using \code{episerver_serverdetails("driver")}. See \code{\link[odbc]{odbcListDrivers}}
#'   to identify which drivers you have access to.
#' @param max_attempts Integer to specify the number of attempts which will be made
#'   to connect to the server. Defaults to \code{episerver_connect} default.  Workaround
#'   for concurrency bug in RStudio.
#' @keywords episerver
#'
#' @return A tibble of the labels in the layout of `DataLabels`: `Dataset` (the table's name), `VarName` (the column, as the label table writes it, or the new name when a lazy table renames it), `LabelType` (`Var` for a variable label, `Opt` for a value label), `DataCode` (the code of a value label) and `LabelName` (the label). Variable labels come first, then value labels in code order, for each table in turn.
#'
#' @inheritDotParams episerver_connect encrypt trust_certificate
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Import the labels of APC in Analysis.dbo, from the label table that
#' # holds them
#' labels = episerver_getlabels("APC")
#'
#' # Import the labels of a lazy table
#' labels = episerver_quickconnect("ED") |>
#'   episerver_getlabels()
#'
#' # Import APC labels from one label table, in a non-default location
#' labels = episerver_getlabels(
#'   dataset = "APC",
#'   lbl_table = "DataLabelsNew",
#'   lbl_schema = "dbo",
#'   lbl_db = "HospitalAPC"
#'   )
#' }
#'

episerver_getlabels <- function(dataset, lbl_table = NULL, lbl_schema = NULL, lbl_db = NULL, driver = NULL, max_attempts = NULL, ...) {

  # check required arguments present
  if (is_invalid(dataset)) {
    stop("Function requires argument 'dataset' to be supplied")
  }

  # A lazy table brings its connection; a table's name needs one, which is
  # closed when the labels have been read
  if (inherits(dataset, "tbl_sql")) {

    conn  <- dataset$src$con

  } else if (is.character(dataset)) {

    conn  <- episerver_connect(driver = driver, max_attempts = max_attempts, ...)
    on.exit(tryCatch(DBI::dbDisconnect(conn), error = function(e) NULL),
            add = TRUE)

  } else {

    stop("The supplied arguments do not resolve to a valid labels file. Labels cannot be loaded")

  }
  query <- function(sql) DBI::dbGetQuery(conn, sql)

  if (is.character(dataset)) {
    target <- .lbl_target(dataset, lbl_db, lbl_schema, lbl_table)
    .lbl_get(query, target$db, target$schema, target$table, target$label)
  } else {
    .lbl_get_lazy(query, dataset, lbl_db, lbl_schema, lbl_table)
  }

}


# The database, schema and name of the table that a lazy table reads, from
# the first table path in its query
#' @noRd
.lbl_table_path <- function(dataset) {

  # Recursive function to find the 'x' with class 'dbplyr_table_path'
  find_dbplyr_table_path <- function(query_structure) {

    # Check if the current structure is a list and has an element named 'x'
    if (is.list(query_structure) && "x" %in% names(query_structure)) {

      # Access the 'x' element
      x_element <- query_structure$x

      # Check if the class of 'x' is 'dbplyr_table_path'
      if ("dbplyr_table_path" %in% class(x_element)) {
        return(x_element)
      }

      # If 'x' is a list, continue searching recursively
      return(find_dbplyr_table_path(x_element))
    }

    # Return NULL if no match is found
    return(NULL)
  }

  table_info <- find_dbplyr_table_path(dataset$lazy_query)

  # Remove any brackets, quotes and backquotes, and split by "."
  table_parts <- if (is.null(table_info)) character() else {
    strsplit(gsub('[]["`]', "", table_info), "\\.")[[1]]
  }

  if (length(table_parts) != 3) {
    stop("The structure of lazy_query does not match expected format. Labels cannot be applied.")
  }

  table_parts

}


# The table whose labels are wanted, from its database, schema and name
# (`parts`, from a lazy table) or its name alone (in the default database and
# schema), and the one label table that the lbl_* arguments name, if any, as
# c(db, schema, table), each part defaulting to the table's database, ref
# and DataLabels as before the labels lookup
#' @noRd
.lbl_target <- function(parts, lbl_db = NULL, lbl_schema = NULL, lbl_table = NULL) {

  if (length(parts) == 1) {
    parts <- c(episerver_serverdetails("default_db"),
               episerver_serverdetails("default_schema"), parts)
  }

  given <- !c(is_invalid(lbl_db), is_invalid(lbl_schema), is_invalid(lbl_table))
  label <- if (any(given)) {
    c(db     = if (given[1]) lbl_db else parts[1],
      schema = if (given[2]) lbl_schema else "ref",
      table  = if (given[3]) lbl_table else "DataLabels")
  }

  list(db = parts[1], schema = parts[2], table = parts[3], label = label)

}


# The columns of the tables that a lazy query reads, in the order in which it
# reads them: the table (Path, as dbplyr writes it, NA for one that is not a
# table on the server), the column (Column) and its name in the result (Name,
# NA when the result leaves it out). A column that the query computes stands
# for the one whose name it takes, if any.
#' @noRd
.lbl_columns <- function(q) {

  if (inherits(q, "tbl_lazy")) q <- q$lazy_query
  if (!is.list(q)) {
    return(data.frame(Path = character(), Column = character(),
                      Name = character()))
  }

  # The columns of query x, whose columns `var` the query names `name`
  named <- function(x, var, name) {
    d <- .lbl_columns(x)
    .lbl_rename(d, "Name", d$Name, var, name)
  }

  if (inherits(q, "lazy_base_query")) {
    path <- if (inherits(q$x, "dbplyr_table_path")) as.character(q$x) else NA_character_
    data.frame(Path = rep(path, length(q$vars)), Column = q$vars, Name = q$vars)

  } else if (inherits(q, "lazy_select_query")) {
    var <- q$select$name
    column <- vapply(q$select$expr, is.symbol, logical(1))
    var[column] <- vapply(q$select$expr[column], as.character, character(1))
    named(q$x, var, q$select$name)

  } else if (inherits(q, "lazy_multi_join_query")) {
    tables <- c(list(q$x), q$joins$table)
    do.call(rbind, lapply(seq_along(tables), function(i) {
      from <- q$vars$table == i
      named(tables[[i]], q$vars$var[from], q$vars$name[from])
    }))

  } else if (inherits(q, "lazy_rf_join_query")) {
    rbind(named(q$x, q$vars$x, q$vars$name), named(q$y, q$vars$y, q$vars$name))

  } else if (inherits(q, "lazy_semi_join_query")) {
    named(q$x, q$vars$var, q$vars$name)

  } else if (inherits(q, "lazy_union_query")) {
    # A column is followed where every part gives it the same column, as
    # pivot_longer() stacks different columns under one name
    d <- do.call(rbind, lapply(c(list(q$x), q$unions$table), .lbl_columns))
    several <- tapply(tolower(d$Column), d$Name, function(x) length(unique(x)) > 1)
    d$Name[d$Name %in% names(which(several))] <- NA
    d

  } else {
    # Any other query, such as intersect(), keeps the names of its first
    .lbl_columns(q$x)
  }

}


# The rows of data frame d under the names `to` whose `from` is the row's
# `key`, in its column `column`: a row for each name, or one with NA for none
#' @noRd
.lbl_rename <- function(d, column, key, from, to) {
  names <- unname(split(to, from)[as.character(key)])
  names[!lengths(names)] <- NA_character_
  d <- d[rep(seq_len(nrow(d)), lengths(names)), , drop = FALSE]
  d[[column]] <- as.character(unlist(names))
  d
}


# The labels of the tables that a lazy table reads, as .lbl_get() returns
# them, each under the name that the result gives its column, so that each
# column takes the labels of the table it comes from. A name that differs only
# in case stays as the label table writes it. A table and those that its Link
# rows name are one dataset, as in sqldta: a label filed under any of them is
# for the column of its name in all of them, and the first table's comes
# first. A label of a column that is not in the result keeps its name, unless
# a column of another dataset has it. A message names each table that has no
# labels, unless the query takes no column from it or another table of its
# dataset labels them.
#' @noRd
.lbl_get_lazy <- function(query, dataset, lbl_db = NULL, lbl_schema = NULL,
                          lbl_table = NULL) {

  columns <- .lbl_columns(dataset)

  # The tables, by the database, schema and name in their paths, without any
  # brackets, quotes and backquotes. A temporary table has no labels.
  paths <- unique(columns$Path)
  parts <- strsplit(gsub('[]["`]', "", paths), ".", fixed = TRUE)
  paths <- paths[lengths(parts) == 3]
  parts <- parts[lengths(parts) == 3]
  if (!length(parts)) {
    stop("The structure of lazy_query does not match expected format. Labels cannot be applied.")
  }
  targets <- lapply(parts, .lbl_target, lbl_db, lbl_schema, lbl_table)
  reads <- lapply(targets, function(t) {
    .lbl_read(query, t$db, t$schema, t$table, t$label)
  })

  # The dataset of each table: the first table that links to it, or itself
  id <- function(db, schema, table) tolower(paste(db, schema, table, sep = "\r"))
  ids <- vapply(targets, function(t) id(t$db, t$schema, t$table), character(1))
  set <- seq_along(targets)
  for (i in rev(set)) {
    links <- .lbl_links(reads[[i]]$rows, targets[[i]]$schema)
    set[ids %in% id(targets[[i]]$db, links$Schema, links$Table)] <- i
  }

  columns$Set <- set[match(columns$Path, paths)]
  # The columns in the result. Labels match names in any case, so of names that
  # differ only in case the first alone takes labels.
  names <- colnames(dataset)
  names <- names[!duplicated(tolower(names))]
  columns <- columns[columns$Name %in% names, , drop = FALSE]
  key <- function(set, column) paste(set, tolower(column), sep = "\r")
  # Each column's name once, as union_all() can read a table more than once
  from <- key(columns$Set, columns$Column)
  once <- !duplicated(tolower(paste(from, columns$Name, sep = "\r")))
  own <- lapply(seq_along(targets), function(i) {
    .lbl_tibble(reads[[i]]$rows, targets[[i]]$table)
  })
  labels <- do.call(rbind, lapply(seq_along(targets), function(i) {
    d <- own[[i]]
    d$Column <- d$VarName
    d <- .lbl_rename(d, "VarName", key(rep(set[i], nrow(d)), d$VarName),
                     from[once], columns$Name[once])
    left <- is.na(d$VarName)
    kept <- left | tolower(d$VarName) == tolower(d$Column)
    d$VarName[kept] <- d$Column[kept]
    d$Column <- NULL
    d[!left | !tolower(d$VarName) %in% tolower(columns$Name), , drop = FALSE]
  }))

  for (i in which(!vapply(own, nrow, integer(1)))) {
    given <- columns$Name[columns$Path %in% paths[i]]
    if (length(given) && !any(tolower(given) %in% tolower(labels$VarName))) {
      message(.lbl_none(reads[[i]], targets[[i]]$schema, targets[[i]]$table))
    }
  }
  labels

}
