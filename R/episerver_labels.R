# The label tables of an EpiServer database and the rows they hold for a
# table. Two layouts are read:
# - DataProperties (ref.DataProperties, the label table sqldta reads): rows
#   filed by TableSchema and TableName, with ColumnName, PropertyType,
#   PropertyCode and PropertyText, and, where the table has them,
#   PropertyTheme and PropertyThemeOrder, which group dataset notes;
# - DataLabels (ref.DataLabels, dbo.DataLabels and other tables whose name
#   holds DataLabels): rows filed by Dataset, the table's name alone, with
#   VarName, LabelType, DataCode, LabelName and DataType.
# A table takes its labels from the first label table, in the order of
# .lbl_sql_sources(), that holds rows for it, so that a table keeps its labels
# while the labels move from DataLabels to DataProperties. Rows are read in
# the shape of DataProperties and normalised by .lbl_normalise(). The Dataset
# Browser and episerver_getlabels() (through .lbl_get() and .lbl_get_lazy())
# both use it.

# Columns each layout must have for its label table to be offered. DataType
# is required of DataLabels tables, as before DataProperties, but not read.
#' @noRd
.lbl_layouts <- list(
  properties = c("TableSchema", "TableName", "ColumnName", "PropertyType",
                 "PropertyCode", "PropertyText"),
  labels     = c("Dataset", "VarName", "LabelType", "LabelName", "DataCode",
                 "DataType")
)

# Columns a DataProperties table may also have: the theme of a row, as a
# heading for dataset notes, and the order of the themes. They are read
# where a label table has both, and a label table without them is offered
# as before.
#' @noRd
.lbl_themes <- c("PropertyTheme", "PropertyThemeOrder")

# Row types, by their name in either layout in lower case, as read: the names
# of DataProperties, the 1.0.0 names of sqldta (DataLabel) and the names of
# the DataLabels layout (Opt, Var, NoteVar, NoteDta, DtaLabel). Other types,
# such as VariableFormat (Stata display formats), are not read.
#' @noRd
.lbl_types <- c(
  valuelabel = "ValueLabel",    opt = "ValueLabel",
  variablelabel = "VariableLabel", var = "VariableLabel",
  variablenote = "VariableNote",  notevar = "VariableNote",
  datasetnote = "DatasetNote",    notedta = "DatasetNote",
  datasetdescription = "DatasetDescription",
  datasetlabel = "DatasetLabel",  datalabel = "DatasetLabel",
  dtalabel = "DatasetLabel",
  link = "Link"
)


# ── SQL ─────────────────────────────────────────────────────────────────────

# An identifier in brackets, or a name of several parts, each in brackets
#' @noRd
.sql_ident <- function(...) {
  paste0("[", gsub("]", "]]", c(...), fixed = TRUE), "]", collapse = ".")
}

# A string literal; N'...' when unicode is TRUE
#' @noRd
.sql_quote <- function(x, unicode = FALSE) {
  paste0(if (unicode) "N", "'", gsub("'", "''", x, fixed = TRUE), "'")
}

# A Unicode LIKE pattern that finds `term` anywhere in a text, with LIKE's
# wildcards and the escape character escaped, for LIKE ... ESCAPE '\'
#' @noRd
.sql_like <- function(term) {
  .sql_quote(paste0("%", gsub("([\\\\%_[])", "\\\\\\1", term), "%"), TRUE)
}

# The label tables of database db that have every column of their layout,
# tables or views, in the order a table's labels are looked for:
# ref.DataProperties, then tables named DataLabels, then DataLabelsNew, then
# others whose name holds DataLabels, each in ref before other schemas.
# Returns TABLE_SCHEMA, TABLE_NAME, Layout ("properties" or "labels") and
# Themes, 1 for a DataProperties table with the theme columns (.lbl_themes),
# otherwise 0.
#' @noRd
.lbl_sql_sources <- function(db) {
  has_all <- function(cols) {
    sprintf(
      "(SELECT COUNT(DISTINCT c.COLUMN_NAME)
          FROM %s.INFORMATION_SCHEMA.COLUMNS c
          WHERE c.TABLE_SCHEMA = t.TABLE_SCHEMA
            AND c.TABLE_NAME   = t.TABLE_NAME
            AND c.COLUMN_NAME IN (%s)) = %d",
      .sql_ident(db), paste(.sql_quote(cols), collapse = ", "), length(cols)
    )
  }
  sprintf(
    "SELECT t.TABLE_SCHEMA, t.TABLE_NAME,
       CASE WHEN t.TABLE_NAME = 'DataProperties' THEN 'properties'
            ELSE 'labels' END AS Layout,
       CASE WHEN t.TABLE_NAME = 'DataProperties' AND %s THEN 1
            ELSE 0 END AS Themes
     FROM %s.INFORMATION_SCHEMA.TABLES t
     WHERE (t.TABLE_SCHEMA = 'ref' AND t.TABLE_NAME = 'DataProperties'
            AND %s)
        OR (t.TABLE_NAME LIKE '%%DataLabels%%'
            AND %s)
     ORDER BY
       CASE WHEN t.TABLE_NAME = 'DataProperties' THEN 0
            WHEN t.TABLE_NAME = 'DataLabels'     THEN 1
            WHEN t.TABLE_NAME = 'DataLabelsNew'  THEN 2
            ELSE 3 END,
       CASE WHEN t.TABLE_SCHEMA = 'ref' THEN 0 ELSE 1 END,
       t.TABLE_SCHEMA, t.TABLE_NAME",
    has_all(.lbl_themes), .sql_ident(db), has_all(.lbl_layouts$properties),
    has_all(.lbl_layouts$labels)
  )
}

# The condition that selects the rows of table schema.table from a label
# table of the layout given. DataProperties rows are compared with Unicode
# literals and DataLabels rows with plain ones, as sqldta does, so that an
# index on either can serve the comparison.
#' @noRd
.lbl_where <- function(layout, schema, table) {
  if (layout == "properties") {
    paste("TableSchema =", .sql_quote(schema, TRUE),
          "AND TableName =", .sql_quote(table, TRUE))
  } else {
    paste("Dataset =", .sql_quote(table))
  }
}

# Which of the label tables `sources` (from .lbl_sql_sources()) is the first
# to hold rows for table schema.table: Source is its row number in
# `sources`, or 0 when none does
#' @noRd
.lbl_sql_pick <- function(db, sources, schema, table) {
  whens <- vapply(seq_len(nrow(sources)), function(i) {
    sprintf("WHEN EXISTS (SELECT 1 FROM %s WHERE %s) THEN %d",
            .sql_ident(db, sources$TABLE_SCHEMA[i], sources$TABLE_NAME[i]),
            .lbl_where(sources$Layout[i], schema, table), i)
  }, character(1))
  paste0("SELECT CASE\n  ", paste(whens, collapse = "\n  "),
         "\n  ELSE 0 END AS Source")
}

# The rows of table schema.table in one label table (a row of `sources`),
# with the columns named as in DataProperties, and the theme columns where
# the label table has them (Themes). values chooses value labels (TRUE) or
# every other type (FALSE), as a table can have many thousands of value
# labels.
#' @noRd
.lbl_sql_rows <- function(db, source, schema, table, values = FALSE) {
  properties <- source$Layout == "properties"
  columns <- if (properties) {
    paste0("ColumnName, PropertyType, PropertyCode, PropertyText",
           if (isTRUE(source$Themes == 1)) {
             ", PropertyTheme, PropertyThemeOrder"
           })
  } else {
    paste("VarName AS ColumnName, LabelType AS PropertyType,",
          "DataCode AS PropertyCode, LabelName AS PropertyText")
  }
  type <- if (properties) "PropertyType" else "LabelType"
  value_types <- if (properties) {
    .sql_quote("ValueLabel", TRUE)
  } else {
    paste(.sql_quote(c("Opt", "ValueLabel")), collapse = ", ")
  }
  sprintf(
    "SELECT %s
     FROM %s
     WHERE %s
       AND %s %sIN (%s)",
    columns,
    .sql_ident(db, source$TABLE_SCHEMA, source$TABLE_NAME),
    .lbl_where(source$Layout, schema, table),
    type, if (values) "" else "NOT ", value_types
  )
}

# The dataset labels that the label tables `sources` hold for the tables of
# schema, as Source (the row number in `sources`), TableName and Label. Each
# label table but the last also gives every table it holds rows for, with
# no Label, so that .lbl_dataset_labels() can take each table's label from
# the first label table that holds rows for it. Names and labels take the
# database's collation, so that label tables of different collations can be
# read together.
#' @noRd
.lbl_sql_dataset_labels <- function(db, sources, schema) {
  parts <- vapply(seq_len(nrow(sources)), function(i) {
    from <- .sql_ident(db, sources$TABLE_SCHEMA[i], sources$TABLE_NAME[i])
    properties <- sources$Layout[i] == "properties"
    in_schema <- paste("TableSchema =", .sql_quote(schema, TRUE))
    labels <- if (properties) {
      sprintf(
        "SELECT %d AS Source, TableName COLLATE DATABASE_DEFAULT AS TableName,
           PropertyText COLLATE DATABASE_DEFAULT AS Label
         FROM %s
         WHERE %s
           AND PropertyType IN (N'DatasetLabel', N'DataLabel')",
        i, from, in_schema)
    } else {
      sprintf(
        "SELECT %d AS Source, Dataset COLLATE DATABASE_DEFAULT AS TableName,
           LabelName COLLATE DATABASE_DEFAULT AS Label
         FROM %s
         WHERE LabelType IN ('DtaLabel', 'DatasetLabel', 'DataLabel')",
        i, from)
    }
    held <- if (i < nrow(sources)) {
      sprintf(
        "SELECT DISTINCT %d, %s COLLATE DATABASE_DEFAULT,
           CAST(NULL AS nvarchar(1))
         FROM %s%s",
        i, if (properties) "TableName" else "Dataset", from,
        if (properties) paste0("\n         WHERE ", in_schema) else "")
    }
    paste(c(labels, held), collapse = "\nUNION ALL\n")
  }, character(1))
  paste(parts, collapse = "\nUNION ALL\n")
}


# ── Rows ────────────────────────────────────────────────────────────────────

# Label rows in one shape: Column (as stored), Key (the column in lower case,
# for matching, as SQL Server matches names), Type (a name of .lbl_types),
# Code, Text, Theme ("" without one) and ThemeOrder (NA without one),
# trimmed, with rows of other types and rows without text dropped. Value
# labels keep the first row for each column and code, and variable and
# dataset labels the first for each column. A link given under two numbers
# keeps both, so that .lbl_table() can place it at the lower.
#' @noRd
.lbl_normalise <- function(rows) {
  empty <- data.frame(Column = character(), Key = character(),
                      Type = character(), Code = character(),
                      Text = character(), Theme = character(),
                      ThemeOrder = numeric(), stringsAsFactors = FALSE)
  if (is.null(rows) || !nrow(rows)) return(empty)
  text <- function(x) {
    x <- trimws(as.character(x))
    x[is.na(x)] <- ""
    x
  }
  out <- data.frame(
    Column = text(rows$ColumnName),
    Type   = unname(.lbl_types[tolower(text(rows$PropertyType))]),
    Code   = text(rows$PropertyCode),
    Text   = text(rows$PropertyText),
    Theme  = if (is.null(rows$PropertyTheme)) "" else text(rows$PropertyTheme),
    ThemeOrder = if (is.null(rows$PropertyThemeOrder)) NA_real_ else {
      suppressWarnings(as.numeric(rows$PropertyThemeOrder))
    },
    stringsAsFactors = FALSE
  )
  out$Key <- tolower(out$Column)
  out <- out[!is.na(out$Type) & nzchar(out$Text), , drop = FALSE]
  single <- out$Type %in% c("VariableLabel", "DatasetLabel")
  key <- paste(out$Type, out$Key,
               ifelse(out$Type %in% c("ValueLabel", "Link"), out$Code, ""),
               ifelse(single | out$Type == "ValueLabel", "", out$Text),
               sep = "\r")
  out <- out[!duplicated(key), c("Column", "Key", "Type", "Code", "Text",
                                 "Theme", "ThemeOrder")]
  rownames(out) <- NULL
  out
}

# Each table's dataset label from the rows of .lbl_sql_dataset_labels(): the
# label in the first label table that holds rows for the table, trimmed.
# Named by the table's name in lower case, as SQL Server matches names;
# tables without a label are left out.
#' @noRd
.lbl_dataset_labels <- function(rows) {
  if (is.null(rows) || !nrow(rows)) {
    return(stats::setNames(character(), character()))
  }
  key <- tolower(trimws(as.character(rows$TableName)))
  label <- trimws(as.character(rows$Label))
  label[is.na(label)] <- ""
  first <- stats::ave(rows$Source, key, FUN = min)
  keep <- rows$Source == first & nzchar(label)
  out <- stats::setNames(label[keep], key[keep])
  out[!duplicated(names(out))]
}

# The order of codes: numbers first, by value, then other codes as text
#' @noRd
.lbl_code_order <- function(code) {
  num <- suppressWarnings(as.numeric(code))
  order(is.na(num), num, code, method = "radix")
}

# The labels of a table from normalised rows, with its value labels in
# `values` when they were read separately: per column (Key) its label, notes
# and value labels, and for the table its label, description, notes with
# their themes (note_themes, "" without one) and linked tables. Notes and
# description paragraphs with a code come first, in the order of their codes
# (numerically when every code of the set is a number), then the others in
# the order of the rows, as sqldta applies them. Dataset notes are first put
# in the order of their themes: by each theme's least ThemeOrder, then its
# name, with notes without a theme last. Linked tables are in the order in
# which sqldta joins them: those whose code is a number by that number, then
# the others by name, a table given twice only at the first of its places.
#' @noRd
.lbl_table <- function(rows, values = NULL) {
  by_type <- function(df, type) df[df$Type == type, , drop = FALSE]
  by_code <- function(df) {
    num <- suppressWarnings(as.numeric(df$Code))
    coded <- nzchar(df$Code)
    list(!coded, if (all(!is.na(num[coded]))) num else df$Code)
  }
  in_order <- function(df) {
    df$Text[do.call(order, c(by_code(df), list(seq_len(nrow(df)),
                                                method = "radix")))]
  }
  in_themes <- function(df) {
    theme <- if (is.null(df$Theme)) rep("", nrow(df)) else df$Theme
    first <- rep(NA_real_, nrow(df))
    if (!is.null(df$ThemeOrder) && nrow(df)) {
      first <- stats::ave(df$ThemeOrder, theme, FUN = function(x) {
        if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
      })
    }
    i <- do.call(order, c(list(!nzchar(theme), first, theme), by_code(df),
                          list(seq_len(nrow(df)), method = "radix")))
    list(text = df$Text[i], themes = theme[i])
  }

  labels <- by_type(rows, "VariableLabel")
  notes  <- by_type(rows, "VariableNote")
  vals   <- by_type(if (is.null(values)) rows else values, "ValueLabel")
  vals   <- vals[.lbl_code_order(vals$Code), , drop = FALSE]
  links  <- by_type(rows, "Link")
  links  <- links[order(suppressWarnings(as.numeric(links$Code)),
                        tolower(links$Text), method = "radix"), , drop = FALSE]
  again  <- duplicated(paste(links$Key, tolower(links$Text), sep = "\r"))
  links  <- links[!again, , drop = FALSE]
  dataset_notes <- in_themes(by_type(rows, "DatasetNote"))

  list(
    label  = stats::setNames(labels$Text, labels$Key),
    notes  = lapply(split(notes, notes$Key), in_order),
    values = split(vals[c("Code", "Text")], vals$Key),
    dataset = list(
      label = by_type(rows, "DatasetLabel")$Text[1],
      description = in_order(by_type(rows, "DatasetDescription")),
      notes = dataset_notes$text,
      note_themes = dataset_notes$themes,
      links = data.frame(Key = links$Column, Table = links$Text,
                         stringsAsFactors = FALSE)
    )
  )
}

# The linked tables of a table in `schema`, from its normalised rows, in the
# order of .lbl_table(): Key, Schema and Table. A table named without a
# schema is in the main table's, so one given with and without it is kept
# once, at the first of its places.
#' @noRd
.lbl_links <- function(rows, schema) {
  links <- .lbl_table(rows)$dataset$links
  named <- grepl(".", links$Table, fixed = TRUE)
  links$Schema <- rep(schema, nrow(links))
  links$Schema[named] <- sub("[.].*", "", links$Table[named])
  links$Table <- sub("^[^.]*[.]", "", links$Table)
  again <- duplicated(tolower(paste(links$Key, links$Schema, links$Table,
                                    sep = "\r")))
  links[!again, c("Key", "Schema", "Table"), drop = FALSE]
}

# The dataset notes of a table (`dataset`, with notes and note_themes from
# .lbl_table(), in order) in groups, each to show under its heading: a group
# for each theme, and one headed Other for the notes without a theme; or one
# group without a heading (theme NA) when no note has a theme. The Dataset
# Browser's Collection tab and the dictionaries show them so.
#' @noRd
.lbl_note_groups <- function(dataset) {
  notes <- dataset$notes
  themes <- dataset$note_themes
  if (is.null(themes)) themes <- rep("", length(notes))
  if (!length(notes)) return(list())
  if (!any(nzchar(themes))) {
    return(list(list(theme = NA_character_, notes = notes)))
  }
  lapply(unique(themes), function(theme) {
    list(theme = if (nzchar(theme)) theme else "Other",
         notes = notes[themes == theme])
  })
}


# ── Labels for scripts ──────────────────────────────────────────────────────

# The layout of a table from its columns, in any case: "properties" or
# "labels", or NA when it has every column of neither. DataType, which
# .lbl_sql_sources() asks of a DataLabels table, is not needed to read one,
# and was never asked of a label table named to episerver_getlabels().
#' @noRd
.lbl_layout <- function(columns) {
  has <- function(layout) all(tolower(layout) %in% tolower(columns))
  if (has(.lbl_layouts$properties)) return("properties")
  if (has(setdiff(.lbl_layouts$labels, "DataType"))) return("labels")
  NA_character_
}

# The labels of table schema.table of database db, value labels among them.
# `label` names one label table to read, as c(db, schema, table) in either
# layout; without it the labels come from the first label table of db that
# holds rows for the table, as in the Dataset Browser. query(sql) runs a
# query. Returns the label table read (source, a row as from
# .lbl_sql_sources(), or NULL), its database (db), the normalised rows
# (rows), and, when no label table holds rows for the table, why (none).
# `values = FALSE` leaves out the value labels, as a table can have many
# thousands.
#' @noRd
.lbl_read <- function(query, db, schema, table, label = NULL, values = TRUE) {
  name <- function(...) paste(c(...), collapse = ".")
  none <- function(...) {
    list(source = NULL, db = db, rows = .lbl_normalise(NULL),
         none = paste0(...))
  }

  if (is.null(label)) {
    sources <- query(.lbl_sql_sources(db))
    if (!nrow(sources)) {
      return(none(db, " has no label table, so ", name(schema, table),
                  " has no labels."))
    }
    i <- query(.lbl_sql_pick(db, sources, schema, table))$Source[1]
    if (is.na(i) || i == 0) {
      return(none("No label table of ", db, " holds labels for ",
                  name(schema, table), "."))
    }
    lbl_db <- db
    source <- sources[i, , drop = FALSE]
  } else {
    lbl_db <- label[[1]]
    source <- .lbl_named(query, label)
  }

  rows <- .lbl_normalise(rbind(
    query(.lbl_sql_rows(lbl_db, source, schema, table)),
    if (values) query(.lbl_sql_rows(lbl_db, source, schema, table, values = TRUE))
  ))
  list(source = source, db = lbl_db, rows = rows, none = NULL)
}

# The label table named by `label`, c(db, schema, table), as a row like those
# of .lbl_sql_sources(), with its layout read from its columns. A table with
# the columns of neither layout is refused.
#' @noRd
.lbl_named <- function(query, label) {
  columns <- query(.browse_sql_columns(label[[1]], label[[2]], label[[3]]))
  layout <- .lbl_layout(columns$col)
  if (is.na(layout)) {
    stop(paste(label, collapse = "."), " is not a label table: it does not ",
         "have the columns of ref.DataProperties (",
         paste(.lbl_layouts$properties, collapse = ", "),
         ") or of DataLabels (",
         paste(setdiff(.lbl_layouts$labels, "DataType"), collapse = ", "),
         ").", call. = FALSE)
  }
  data.frame(TABLE_SCHEMA = label[[2]], TABLE_NAME = label[[3]],
             Layout = layout, stringsAsFactors = FALSE)
}

# The variable and value labels of normalised rows, in the DataLabels layout:
# a tibble with Dataset (`table`), VarName, LabelType (Var or Opt), DataCode
# (NA for Var) and LabelName, variable labels first and value labels in code
# order
#' @noRd
.lbl_tibble <- function(rows, table) {
  vars <- rows[rows$Type == "VariableLabel", , drop = FALSE]
  vals <- rows[rows$Type == "ValueLabel", , drop = FALSE]
  vals <- vals[.lbl_code_order(vals$Code), , drop = FALSE]
  tibble::tibble(
    Dataset   = rep(table, nrow(vars) + nrow(vals)),
    VarName   = c(vars$Column, vals$Column),
    LabelType = rep(c("Var", "Opt"), c(nrow(vars), nrow(vals))),
    DataCode  = c(rep(NA_character_, nrow(vars)), vals$Code),
    LabelName = c(vars$Text, vals$Text)
  )
}

# Why table schema.table has no variable or value labels, from what
# .lbl_read() returned for it
#' @noRd
.lbl_none <- function(read, schema, table) {
  if (!is.null(read$none)) return(read$none)
  paste0(paste(read$db, read$source$TABLE_SCHEMA, read$source$TABLE_NAME,
               sep = "."),
         " holds no labels for ", schema, ".", table, ".")
}

# The variable and value labels of table schema.table of database db, as
# episerver_getlabels() returns them (.lbl_tibble()). The arguments are
# those of .lbl_read(). A message says when there are no labels.
#' @noRd
.lbl_get <- function(query, db, schema, table, label = NULL) {
  r <- .lbl_read(query, db, schema, table, label)
  labels <- .lbl_tibble(r$rows, table)
  if (!nrow(labels)) message(.lbl_none(r, schema, table))
  labels
}
