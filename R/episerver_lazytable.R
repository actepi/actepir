#' Alias an EpiServer table as a `dbplyr` lazy table
#' 
#' This function allows the user to alias a specific table (with a `dbplyr` lazy query).  Note that this function is hard-coded to reference the EpiServer and cannot be used to contact a different server.  It will default to the `Analysis.dbo` namespace unless `schema` and `db` arguments are also supplied.
#' 
#' @param con The connection object which has defined the server connection.
#' @param table The name of the table to be aliased. Argument should be supplied as character.
#' @param schema The name of the schema to be aliased. Argument should be supplied as character. If not supplied, will default to `dbo`.
#' @param db The name of the database to be aliased. Argument should be supplied as character. If not supplied, will default to `Analysis`.
#' @param linked If `TRUE`, the linked tables of the table are joined to it, as [episerver_quickconnect()] describes. Defaults to `FALSE`.
#' 
#' @keywords episerver
#' 
#' @export
#' 
#' @examples 
#' \dontrun{
#' # Alias the APC table in default `Analysis` database
#' apc_tbl = episerver_lazytable("APC")
#' 
#' # Alias the `TestTable` table in non-default `AnalysisArchive` database
#' test_tbl = episerver_lazytable("TestTable", db="AnalysisArchive")
#' }
#'
episerver_lazytable <- function(con, table, schema="dbo", db="Analysis", linked=FALSE) {
  
  # helper function to encapsulate argument validity logic
  is_invalid <- function(arg) {
    missing(arg) || is.null(arg) || (is.atomic(arg) && length(arg) == 1 && is.na(arg))
  }
  
  # check required arguments present
  if (is_invalid(table) | table == "") {
    stop("Function requires argument 'table' to be supplied")
  }
  
  # establish connection and pass to lazy query
  lazytable = con |> dplyr::tbl(dbplyr::in_catalog(db,schema,table))
  
  # join the linked tables, from the table's Link rows
  if (linked) {
    query <- function(sql) DBI::dbGetQuery(con, sql)
    rows <- .lbl_read(query, db, schema, table, values = FALSE)$rows
    lazytable = .linked_join(lazytable, .lbl_links(rows, schema), con, db,
                             paste(schema, table, sep = "."))
  }
  
  return(lazytable)
  
}


# Lazy table `main` (`name`, its schema and name) with its linked tables
# (`links`, from .lbl_links()) joined to it on the server, as sqldta joins
# them: left joins in the order of `links`, each on its key, whose name is
# the same in both tables. A column that an earlier table has is left out,
# with a message. A linked table that cannot be read, or a key that is not in
# both tables, or that repeats in the linked table, stops it.
#' @noRd
.linked_join <- function(main, links, con, db, name) {

  if (!nrow(links)) message(name, " has no linked tables.")
  own <- colnames(main)
  left_out <- character()

  for (i in seq_len(nrow(links))) {

    linked <- paste(links$Schema[i], links$Table[i], sep = ".")
    other <- tryCatch(
      episerver_lazytable(con, links$Table[i], links$Schema[i], db),
      error = function(e) {
        stop("The linked table ", linked, " of ", name, " could not be read: ",
             conditionMessage(e), call. = FALSE)
      }
    )

    # The key as each table names it, as SQL Server matches names in any case
    key <- function(columns, where) {
      found <- columns[match(tolower(links$Key[i]), tolower(columns))]
      if (is.na(found)) {
        stop("The key ", links$Key[i], " of the linked table ", linked, " of ",
             name, " is not a column of ", where, ".", call. = FALSE)
      }
      found
    }
    main_key <- key(own, name)
    other_key <- key(colnames(other), linked)
    repeats <- DBI::dbGetQuery(
      con, .linked_sql_repeats(db, links$Schema[i], links$Table[i], other_key)
    )$Repeats
    if (repeats > 0) {
      stop("The key ", other_key, " repeats in the linked table ", linked,
           ", so joining it would repeat rows of ", name, ". Only 1:1 links ",
           "can be joined.", call. = FALSE)
    }

    columns <- setdiff(colnames(other), other_key)
    again <- tolower(columns) %in% tolower(colnames(main))
    left_out <- c(left_out, sprintf("%s.%s", linked, columns[again]))
    main <- dplyr::left_join(
      main,
      dplyr::select(other, dplyr::all_of(c(other_key, columns[!again]))),
      by = stats::setNames(other_key, main_key)
    )

  }

  if (length(left_out)) {
    message("Columns left out because an earlier table has a column of the ",
            "same name: ", paste(left_out, collapse = ", "), ".")
  }
  main

}


# Whether column key repeats in table schema.table of db: Repeats, 1 or 0.
# Missing keys are passed over, as they match no row.
#' @noRd
.linked_sql_repeats <- function(db, schema, table, key) {
  sprintf(
    "SELECT COUNT(*) AS Repeats
     FROM (SELECT TOP (1) %1$s AS LinkKey
           FROM %2$s
           WHERE %1$s IS NOT NULL
           GROUP BY %1$s
           HAVING COUNT(*) > 1) d",
    .sql_ident(key), .sql_ident(db, schema, table)
  )
}
