# tests/testthat/helper-browse.R
#
# A synthetic EpiServer for the Dataset Browser: databases, schemas, tables
# and views, their columns, and three label tables. It answers the browser's
# SQL by reading it, and stops on any other. The offline tests run the app
# on it, and the harness (dev/harness/fake_episerver.R) and the dry run of
# the live tests (dev/harness/fake_live.R) answer the browser's queries with
# it too.
#
# Analysis has three label tables, in the order the browser looks in them:
# - ref.DataProperties: rows for dbo.APC, dbo.Births, dbo.ACTGHSMYX and
#   stage.APC, with the theme columns; dbo.APC has a description of two
#   paragraphs, notes under two themes and three linked tables, two of them
#   numbered; dbo.Births has the labels of BabySex, a column it no longer
#   has;
# - ref.DataLabels: rows for APC, Births, ED, ACTGHSMYX and the view vw_ED;
# - dbo.DataLabels: rows for Deaths.
# So dbo.APC takes its labels from ref.DataProperties, ED and vw_ED from
# ref.DataLabels, Deaths from dbo.DataLabels, and dbo.Plain has none. Births
# has rows in ref.DataProperties but no dataset label there, so it has no
# dataset label, although ref.DataLabels holds one. With properties = FALSE,
# ref.DataProperties does not exist and those tables fall back to
# ref.DataLabels. HospitalAPC has no label table. Every label is invented.
#
# `rows` are more rows of ref.DataProperties. `fail` holds regular
# expressions (Perl): a query that matches one fails.
# Returns query(sql), calls() (the SQL sent) and handles(sql), which says
# whether a query is the browser's. It uses nothing from actepir, as the
# harness sources it before the package loads.

fake_browse_episerver <- function(properties = TRUE, fail = character(),
                                  rows = NULL) {

  p <- function(schema, table, column, type, code, text, theme = NA,
                order = NA) {
    data.frame(TableSchema = schema, TableName = table, ColumnName = column,
               PropertyType = type, PropertyCode = code, PropertyText = text,
               PropertyTheme = theme, PropertyThemeOrder = as.integer(order),
               stringsAsFactors = FALSE)
  }
  l <- function(dataset, var, type, code, text) {
    data.frame(Dataset = dataset, VarName = var, LabelType = type,
               DataCode = code, LabelName = text, DataType = "varchar",
               stringsAsFactors = FALSE)
  }

  store <- list(
    "ref.DataProperties" = rbind(
      p("dbo", "APC", NA, "DatasetLabel", NA, "Admitted patient care"),
      p("dbo", "APC", NA, "DatasetDescription", "2", "Second paragraph."),
      p("dbo", "APC", NA, "DatasetDescription", "1", "First paragraph."),
      p("dbo", "APC", NA, "DatasetNote", "2", "Coded second.", "General", 1),
      p("dbo", "APC", NA, "DatasetNote", NA, "Not coded.", "Data quality", 7),
      p("dbo", "APC", NA, "DatasetNote", "1", "Coded first.", "General", 1),
      p("dbo", "APC", "Sex", "VariableLabel", NA, "Sex of the patient"),
      p("dbo", "APC", "sex", "VariableLabel", NA, "A second label, not read"),
      p("dbo", "APC", "Sex", "ValueLabel", "2", "Female"),
      p("dbo", "APC", "Sex", "ValueLabel", "10", "Other"),
      p("dbo", "APC", "Sex", "ValueLabel", "1", "Male"),
      p("dbo", "APC", "Sex", "valuelabel", "9", "Not stated"),
      p("dbo", "APC", "Sex", "ValueLabel", "1", "A second label of 1, not read"),
      p("dbo", "APC", "AgeYrs", "VariableLabel", NA, "Age in years (<1 is 0)"),
      p("dbo", "APC", "AgeYrs", "VariableNote", "10", "Tenth note."),
      p("dbo", "APC", "AgeYrs", "VariableNote", NA, "Uncoded note."),
      p("dbo", "APC", "AgeYrs", "VariableNote", "2", "Second note."),
      p("dbo", "APC", "AgeYrs", "VariableFormat", NA, "%9.0f"),
      p("dbo", "APC", "PatientID", "Link", NA, "APC_Extra"),
      p("dbo", "APC", "PatientID", "Link", "10", "APC_Procedures"),
      p("dbo", "APC", "PatientID", "Link", "2", "APC_Diagnoses"),
      p("dbo", "Births", "Weight", "VariableLabel", NA, "Birth weight in grams"),
      p("dbo", "Births", "BabySex", "VariableLabel", NA,
        "Sex of the baby, a column since dropped"),
      p("dbo", "Births", "BabySex", "ValueLabel", "2", "Female"),
      p("dbo", "ACTGHSMYX", NA, "DatasetLabel", NA, "General health survey"),
      p("dbo", "ACTGHSMYX", "RSEX_Y20", "VariableLabel", NA, "Sex of respondent"),
      p("dbo", "ACTGHSMYX", "RSEX_Y20", "ValueLabel", c("1", "2"),
        c("Male", "Female")),
      p("stage", "APC", NA, "DatasetLabel", NA, "Admitted patient care, staged"),
      p("stage", "APC", "Sex", "VariableLabel", NA, "Sex as staged"),
      rows
    ),
    "ref.DataLabels" = rbind(
      l("APC", NA, "DtaLabel", NA, "Old APC label"),
      l("APC", "Sex", "Var", NA, "Old sex label"),
      l("APC", "Sex", "Opt", "1", "M"),
      l("Births", NA, "DtaLabel", NA, "Births, old label"),
      l("Births", "Weight", "Var", NA, "Old weight label"),
      l("ED", NA, "DtaLabel", NA, "Emergency presentations"),
      l("ED", NA, "NoteDta", NA, "Presentations to public hospitals."),
      l("ED", "Triage", "VAR", NA, "Triage category"),
      l("ED", "Triage", "opt", c("2", "1"), c("Emergency", "Resuscitation")),
      l("ED", "Triage", "NoteVar", c("b", "a"), c("Noted second.", "Noted first.")),
      l("vw_ED", "Triage", "Var", NA, "Triage category, from the view"),
      l("ACTGHSMYX", "RSEX_Y20", "Var", NA, "Sex"),
      l("ACTGHSMYX", "RSEX_Y20", "Opt", c("1", "2"), c("Male", "Female"))
    ),
    "dbo.DataLabels" = rbind(
      l("Deaths", NA, "DtaLabel", NA, "Registered deaths"),
      l("Deaths", "Cause", "Var", NA, "Underlying cause of death")
    )
  )
  if (!properties) store[["ref.DataProperties"]] <- NULL

  # Tables and views by database and schema, label tables included, as
  # INFORMATION_SCHEMA.TABLES lists them
  objects <- function(names, views = character()) {
    data.frame(TABLE_NAME = c(names, views),
               TABLE_TYPE = rep(c("BASE TABLE", "VIEW"),
                                c(length(names), length(views))),
               stringsAsFactors = FALSE)
  }
  catalogue <- list(
    Analysis = list(
      dbo   = objects(c("ACTGHSMYX", "APC", "Births", "DataLabels", "Deaths",
                        "ED", "Plain"), "vw_ED"),
      ref   = objects(c("DataLabels", if (properties) "DataProperties",
                        "DataPropertyTables", "StandardPops")),
      stage = objects("APC")
    ),
    HospitalAPC = list(dbo = objects("APC"))
  )

  cols <- function(col, dtype, charlen = NA, numprec = NA, numscale = NA) {
    data.frame(ord = seq_along(col), col = col, dtype = dtype,
               charlen = charlen, numprec = numprec, numscale = numscale,
               stringsAsFactors = FALSE)
  }
  layout <- function(names) cols(names, "nvarchar", 128L)
  columns <- list(
    "Analysis.dbo.ACTGHSMYX" = cols(c("SVYYEAR", "RSEX_Y20"), "int", NA, 10L, 0L),
    "Analysis.dbo.APC" = cols(c("PatientID", "Sex", "AgeYrs",
                                paste0("Diagnosis", 1:40)),
                              rep(c("int", "varchar"), c(3, 40)),
                              rep(c(NA, 10L), c(3, 40)),
                              rep(c(10L, NA), c(3, 40)),
                              rep(c(0L, NA), c(3, 40))),
    "Analysis.dbo.Births" = cols("Weight", "decimal", NA, 7L, 1L),
    "Analysis.dbo.Deaths" = cols("Cause", "varchar", -1L),
    "Analysis.dbo.ED" = cols(c("PresentationDateTime", "Triage"),
                             c("datetime", "char"), c(NA, 1L)),
    "Analysis.dbo.Plain" = cols("x", "int", NA, 10L, 0L),
    "Analysis.dbo.vw_ED" = cols("Triage", "char", 1L),
    "Analysis.stage.APC" = cols("Sex", "int", NA, 10L, 0L),
    "HospitalAPC.dbo.APC" = cols("Sex", "int", NA, 10L, 0L),
    "Analysis.ref.DataProperties" = layout(c("TableSchema", "TableName",
                                             "ColumnName", "PropertyType",
                                             "PropertyCode", "PropertyText",
                                             "PropertyTheme",
                                             "PropertyThemeOrder")),
    "Analysis.ref.DataLabels" = layout(c("Dataset", "VarName", "LabelType",
                                         "DataCode", "LabelName", "DataType")),
    "Analysis.dbo.DataLabels" = layout(c("Dataset", "VarName", "LabelType",
                                         "DataCode", "LabelName", "DataType"))
  )

  # When each object was made and last altered, and its rows, invented: one
  # month apart in the order of the catalogue, altered 100 days after, with
  # rows for tables and none for views
  rows <- c(ACTGHSMYX = 45210, APC = 1234567, Births = 5300, Deaths = 2104,
            ED = 890000, Plain = 0, StandardPops = 19)
  details <- function(db, schema) {
    t <- catalogue[[db]][[schema]]
    if (is.null(t)) t <- objects(character())
    created <- as.POSIXct("2020-01-15 09:30:00", tz = "UTC") +
      (seq_len(nrow(t)) - 1) * 30 * 86400
    data.frame(TableName = t$TABLE_NAME, Created = created,
               Altered = created + 100 * 86400,
               ApproxRows = ifelse(t$TABLE_TYPE == "VIEW", NA,
                                   unname(rows[t$TABLE_NAME])),
               stringsAsFactors = FALSE)
  }

  # The rows of each table, invented, for the Profiler: 150 for dbo.APC
  # and 30 for the others.
  # Sex, RSEX_Y20 and Triage hold codes with value labels, one without
  # (4, 3 and "3") and NULLs; Cause holds blank text.
  rows_of <- function(key) {
    d <- columns[[key]]
    if (is.null(d)) return(NULL)
    n <- if (key == "Analysis.dbo.APC") 150 else 30
    i <- seq_len(n)
    cycle <- function(x) x[(i - 1) %% length(x) + 1]
    out <- lapply(seq_len(nrow(d)), function(j) {
      col <- d$col[j]
      switch(
        col,
        PatientID = i,
        Sex = cycle(c(1L, 2L, 2L, 1L, 9L, 2L, 1L, 4L, NA, 10L)),
        AgeYrs = (i * 7L) %% 100L,
        SVYYEAR = 2015L + i %% 10L,
        RSEX_Y20 = cycle(c(1L, 2L, 2L, 1L, 3L, NA)),
        Triage = cycle(c("1", "2", "3", "2", NA)),
        PresentationDateTime = as.POSIXct("2024-01-01 08:00:00", tz = "UTC") +
          i * 3600,
        Weight = 2500 + i * 12.5,
        Cause = cycle(c("Ischaemic heart disease", "  ", NA,
                        strrep("Long text ", 30))),
        Diagnosis1 = cycle(c("I21.0", "J18.9", "S72.0")),
        if (d$dtype[j] %in% c("int", "decimal")) i else rep(NA_character_, n)
      )
    })
    names(out) <- d$col
    as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
  }
  # The column a profile query reads: the first [name] before FROM
  profiled <- function(sql) {
    select <- sub("(?s)\\s*FROM \\[.*$", "", sql, perl = TRUE)
    sub("^\\[(.*)\\]$", "\\1", regmatches(select, regexpr("\\[[^]]+\\]", select)))
  }

  # Reading the SQL: the quoted values in order, the first [database], and
  # the [database].[schema].[table] after FROM
  quoted <- function(sql) {
    gsub("^N?'|'$", "", regmatches(sql, gregexpr("N?'[^']*'", sql))[[1]])
  }
  database <- function(sql) {
    sub("^FROM \\[([^]]+)\\]$", "\\1",
        regmatches(sql, regexpr("FROM \\[[^]]+\\]", sql)))
  }
  from <- function(sql) {
    m <- regmatches(sql, regexec(
      "FROM \\[[^]]+\\]\\.\\[([^]]+)\\]\\.\\[([^]]+)\\]", sql))[[1]]
    paste0(m[2], ".", m[3])
  }
  # The rows of a label table that a .lbl_where() condition selects; names
  # are matched in any case, as SQL Server matches them
  held <- function(table, where) {
    d <- store[[table]]
    v <- tolower(quoted(where))
    if (grepl("TableSchema", where, fixed = TRUE)) {
      d[tolower(d$TableSchema) %in% v[1] & tolower(d$TableName) %in% v[2], ,
        drop = FALSE]
    } else {
      d[tolower(d$Dataset) %in% v[1], , drop = FALSE]
    }
  }
  as_properties <- function(d) {
    if (!"Dataset" %in% names(d)) return(d)
    data.frame(TableSchema = rep(NA_character_, nrow(d)), TableName = d$Dataset,
               ColumnName = d$VarName, PropertyType = d$LabelType,
               PropertyCode = d$DataCode, PropertyText = d$LabelName,
               stringsAsFactors = FALSE)
  }
  # Whether text x holds the term of a LIKE ... ESCAPE '\' pattern in the
  # SQL, in any case
  like <- function(sql, x) {
    m <- regmatches(sql, regexec("LIKE LOWER\\(N'((?:[^']|'')*)'\\) ESCAPE",
                                 sql, perl = TRUE))[[1]][2]
    term <- gsub("\\\\(.)", "\\1", gsub("''", "'", sub("^%(.*)%$", "\\1", m)))
    x <- as.character(x)
    !is.na(x) & grepl(tolower(term), tolower(x), fixed = TRUE)
  }
  is_label_table <- function(name) {
    grepl("DataLabels", name, ignore.case = TRUE) |
      name %in% c("DataProperties", "DataPropertyTables")
  }

  calls <- character()

  query <- function(sql) {
    calls <<- c(calls, sql)
    for (f in fail) {
      if (grepl(f, sql, perl = TRUE)) stop("Fake failure: ", f, call. = FALSE)
    }

    if (grepl("FROM sys.databases", sql, fixed = TRUE)) {
      return(data.frame(name = c("_Archive", "Analysis", "HospitalAPC",
                                 "master", "model", "msdb", "tempdb")))
    }
    db <- database(sql)

    # Catalogue
    if (grepl("SELECT DISTINCT TABLE_SCHEMA", sql, fixed = TRUE)) {
      return(data.frame(TABLE_SCHEMA = names(catalogue[[db]])))
    }
    if (grepl("AS Layout", sql, fixed = TRUE)) {
      found <- if (db == "Analysis") names(store) else character()
      return(data.frame(
        TABLE_SCHEMA = sub("\\..*", "", found),
        TABLE_NAME   = sub(".*\\.", "", found),
        Layout = ifelse(grepl("DataProperties", found), "properties", "labels"),
        Themes = as.integer(grepl("DataProperties", found)),
        stringsAsFactors = FALSE
      ))
    }
    if (grepl("SELECT TABLE_NAME, TABLE_TYPE", sql, fixed = TRUE)) {
      t <- catalogue[[db]][[quoted(sql)[1]]]
      if (is.null(t)) t <- objects(character())
      if (grepl("TABLE_TYPE IN ('BASE TABLE', 'VIEW')", sql, fixed = TRUE)) {
        t <- t[t$TABLE_TYPE %in% c("BASE TABLE", "VIEW"), , drop = FALSE]
      }
      if (grepl("NOT LIKE '%DataLabels%'", sql, fixed = TRUE)) {
        t <- t[!grepl("DataLabels", t$TABLE_NAME, ignore.case = TRUE), ,
               drop = FALSE]
      }
      if (grepl("NOT IN ('DataProperties', 'DataPropertyTables')", sql,
                fixed = TRUE)) {
        t <- t[!t$TABLE_NAME %in% c("DataProperties", "DataPropertyTables"), ,
               drop = FALSE]
      }
      rownames(t) <- NULL
      return(t)
    }
    if (grepl("AS ord", sql, fixed = TRUE)) {
      v <- quoted(sql)
      found <- columns[[paste(db, v[1], v[2], sep = ".")]]
      return(if (is.null(found)) cols(character(), character()) else found)
    }
    if (grepl("AS ApproxRows", sql, fixed = TRUE)) {
      return(details(db, quoted(sql)[1]))
    }

    # A column's profile, counts and cross tab, and the columns that are
    # keys: dbo.APC's PatientID is its primary key
    if (grepl("sys.indexes", sql, fixed = TRUE)) {
      v <- quoted(sql)
      keys <- list("Analysis.dbo.APC" = "PatientID")[[paste(db, v[1], v[2], sep = ".")]]
      return(data.frame(ColumnName = as.character(keys), stringsAsFactors = FALSE))
    }
    if (grepl("AS ProfileBy", sql, fixed = TRUE)) {
      d <- rows_of(paste0(db, ".", from(sql)))
      select <- sub("(?s)\\s*FROM \\[.*$", "", sql, perl = TRUE)
      names <- sub("^\\[(.*)\\]$", "\\1",
                   regmatches(select, gregexpr("\\[[^]]+\\]", select))[[1]])
      x <- d[[names[1]]]
      y <- d[[names[2]]]
      key <- paste(ifelse(is.na(x), "\r", x), ifelse(is.na(y), "\r", y))
      first <- !duplicated(key)
      n <- as.numeric(table(factor(key, unique(key))))
      return(utils::head(data.frame(ProfileValue = x[first], ProfileBy = y[first],
                                    ProfileCount = n, stringsAsFactors = FALSE),
                         50001))
    }
    if (grepl("AS TotalRows", sql, fixed = TRUE)) {
      x <- rows_of(paste0(db, ".", from(sql)))[[profiled(sql)]]
      present <- x[!is.na(x)]
      has <- function(f) grepl(f, sql, fixed = TRUE)
      return(data.frame(
        TotalRows = length(x), Present = length(present),
        DistinctValues = if (has("COUNT_BIG(DISTINCT")) length(unique(present)) else NA,
        MinValue = if (has("MIN(") && length(present)) min(present) else NA,
        MaxValue = if (has("MAX(") && length(present)) max(present) else NA,
        Blank = if (has("LTRIM(RTRIM(")) sum(trimws(present) == "") else NA,
        stringsAsFactors = FALSE
      ))
    }
    if (grepl("AS ProfileValue", sql, fixed = TRUE)) {
      x <- rows_of(paste0(db, ".", from(sql)))[[profiled(sql)]]
      values <- unique(x)
      n <- vapply(seq_along(values), function(k) {
        if (is.na(values[k])) sum(is.na(x)) else sum(x %in% values[k])
      }, integer(1))
      # Most rows first, then by value, NULL first as SQL Server sorts it
      o <- order(-n, !is.na(values), values)
      return(utils::head(data.frame(ProfileValue = values[o],
                                    ProfileCount = as.numeric(n[o]),
                                    stringsAsFactors = FALSE), 1000))
    }
    # Every column of a schema, or the columns of a database whose names
    # hold a term
    in_db <- function() {
      keys <- names(columns)[startsWith(names(columns), paste0(db, "."))]
      parts <- strsplit(keys, ".", fixed = TRUE)
      do.call(rbind, c(lapply(seq_along(keys), function(i) {
        data.frame(TABLE_SCHEMA = parts[[i]][2], TABLE_NAME = parts[[i]][3],
                   COLUMN_NAME = columns[[keys[i]]]$col, stringsAsFactors = FALSE)
      }), list(data.frame(TABLE_SCHEMA = character(), TABLE_NAME = character(),
                          COLUMN_NAME = character()))))
    }
    if (grepl("SELECT TABLE_NAME, COLUMN_NAME", sql, fixed = TRUE)) {
      d <- in_db()
      d <- d[d$TABLE_SCHEMA == quoted(sql)[1], c("TABLE_NAME", "COLUMN_NAME"),
             drop = FALSE]
      rownames(d) <- NULL
      return(d)
    }
    if (grepl("SELECT TOP 1000 c.TABLE_SCHEMA", sql, fixed = TRUE)) {
      d <- in_db()
      d <- d[!is_label_table(d$TABLE_NAME) & like(sql, d$COLUMN_NAME), ,
             drop = FALSE]
      rownames(d) <- NULL
      return(d)
    }

    # The tables each label table holds rows for, with the columns it gives
    # a variable label, by schema
    if (grepl("AS ColumnKey", sql, fixed = TRUE)) {
      parts <- strsplit(sql, "\nUNION ALL\n", fixed = TRUE)[[1]]
      out <- lapply(parts, function(part) {
        d <- as_properties(store[[from(part)]])
        source <- as.integer(sub("(?s)^SELECT DISTINCT ([0-9]+).*$", "\\1",
                                 part, perl = TRUE))
        if (grepl("TableSchema =", part, fixed = TRUE)) {
          schema <- sub("(?s).*TableSchema = N'([^']*)'.*", "\\1", part, perl = TRUE)
          d <- d[tolower(d$TableSchema) %in% tolower(schema), , drop = FALSE]
        }
        labelled <- tolower(d$PropertyType) %in% c("variablelabel", "var") &
          !is.na(d$PropertyText) & nzchar(trimws(d$PropertyText))
        out <- data.frame(Source = rep(source, nrow(d)), TableName = d$TableName,
                          ColumnKey = ifelse(labelled, tolower(trimws(d$ColumnName)),
                                             NA_character_),
                          stringsAsFactors = FALSE)
        out[!duplicated(out), , drop = FALSE]
      })
      out <- do.call(rbind, out)
      rownames(out) <- NULL
      return(out)
    }
    # The labels of one label table whose text holds a term
    if (grepl("SELECT TOP 1000 TableSchema|SELECT TOP 1000 CAST\\(NULL", sql)) {
      d <- as_properties(store[[from(sql)]])
      types <- quoted(regmatches(sql, regexpr("IN \\([^)]*\\)", sql)))
      d <- d[tolower(d$PropertyType) %in% tolower(types) &
               like(sql, d$PropertyText), , drop = FALSE]
      rownames(d) <- NULL
      return(d)
    }

    # Every table's Link rows, which a live test asks for in sqldta's order
    if (grepl("PropertyType = N'Link'", sql, fixed = TRUE)) {
      d <- store[[from(sql)]]
      d <- d[tolower(d$PropertyType) == "link", , drop = FALSE]
      n <- suppressWarnings(as.numeric(d$PropertyCode))
      return(d[order(is.na(n), n, tolower(d$PropertyText)),
               c("TableSchema", "TableName", "ColumnName", "PropertyText")])
    }

    # Labels: which label table to read, the dataset labels of a schema and
    # the rows of a table
    if (grepl("WHEN EXISTS", sql, fixed = TRUE)) {
      whens <- regmatches(sql, gregexpr(paste0(
        "WHEN EXISTS \\(SELECT 1 FROM \\[[^]]+\\]\\.\\[([^]]+)\\]\\.",
        "\\[([^]]+)\\] WHERE ([^)]*)\\) THEN ([0-9]+)"), sql))[[1]]
      for (w in whens) {
        m <- regmatches(w, regexec(paste0(
          "\\.\\[([^]]+)\\]\\.\\[([^]]+)\\] WHERE ([^)]*)\\) THEN ([0-9]+)"),
          w))[[1]]
        if (nrow(held(paste0(m[2], ".", m[3]), m[4]))) {
          return(data.frame(Source = as.integer(m[5])))
        }
      }
      return(data.frame(Source = 0L))
    }
    if (grepl("AS Source, ", sql, fixed = TRUE)) {
      parts <- strsplit(sql, "\nUNION ALL\n", fixed = TRUE)[[1]]
      out <- lapply(parts, function(part) {
        d <- as_properties(store[[from(part)]])
        source <- as.integer(sub("(?s)^SELECT (DISTINCT )?([0-9]+).*$", "\\2",
                                 part, perl = TRUE))
        if (grepl("TableSchema =", part, fixed = TRUE)) {
          d <- d[tolower(d$TableSchema) %in% tolower(quoted(part)[1]), ,
                 drop = FALSE]
        }
        if (grepl("^SELECT DISTINCT", part)) {
          names <- unique(d$TableName)
          return(data.frame(Source = rep(source, length(names)),
                            TableName = names, Label = NA_character_,
                            stringsAsFactors = FALSE))
        }
        d <- d[tolower(d$PropertyType) %in%
                 c("datasetlabel", "datalabel", "dtalabel"), , drop = FALSE]
        data.frame(Source = rep(source, nrow(d)), TableName = d$TableName,
                   Label = d$PropertyText, stringsAsFactors = FALSE)
      })
      return(do.call(rbind, out))
    }
    if (grepl("AS PropertyText|SELECT ColumnName, PropertyType", sql)) {
      m <- regmatches(sql, regexec(paste0(
        "WHERE (.*?)\\s+AND (PropertyType|LabelType) (NOT )?IN \\(([^)]*)\\)"),
        sql, perl = TRUE))[[1]]
      d <- as_properties(held(from(sql), m[2]))
      types <- tolower(d$PropertyType) %in% tolower(quoted(m[5]))
      d <- d[if (nzchar(m[4])) !types else types, , drop = FALSE]
      rownames(d) <- NULL
      return(d[c("ColumnName", "PropertyType", "PropertyCode", "PropertyText",
                 if (grepl("PropertyTheme", sql, fixed = TRUE)) {
                   c("PropertyTheme", "PropertyThemeOrder")
                 })])
    }

    stop("fake_browse_episerver: unexpected SQL\n", sql, call. = FALSE)
  }

  list(
    query = query,
    calls = function() calls,
    handles = function(sql) {
      grepl("FROM [", sql, fixed = TRUE) ||
        grepl("FROM sys.databases", sql, fixed = TRUE)
    }
  )
}
