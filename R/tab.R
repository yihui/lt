#' Add a title and subtitle
#'
#' @inheritParams lt_align
#' @param title A character scalar. Wrap in [I()] to treat as raw HTML.
#' @param subtitle A character scalar. Wrap in [I()] to treat as raw HTML.
#' @return `x` with the header recorded.
#' @export
#' @examples
#' d = ToothGrowth[1:3, ]
#' lt(d) |> lt_header("Tooth Growth in Guinea Pigs", "First 3 rows")
#' # a title only; raw HTML (wrap in I())
#' lt(d) |> lt_header(I("<em>Tooth</em> Growth"))
lt_header = function(x, title = NULL, subtitle = NULL) {
  x$header = drop_null(list(title = title, subtitle = subtitle))
  x
}

#' Add a column spanner
#'
#' A spanner is a label rendered above a contiguous group of column headers.
#'
#' When called with no `label` or `columns`, infers spanners from column
#' names by splitting on the first `.` or `_` separator. Contiguous columns
#' sharing a prefix are grouped under that prefix, and column labels are
#' shortened to the suffix.
#'
#' @inheritParams lt_align
#' @param label A character scalar — the spanner text. Alternatively, a
#'   two-sided formula `Label ~ col1 + col2` providing both the label (LHS)
#'   and columns (RHS). The LHS can also be a string or [I()]. When missing,
#'   spanners are inferred from column names.
#' @param columns Columns to span: character names, integer positions, or a
#'   one-sided formula (predicate formulas such as `~ endsWith(., "_time")` are
#'   also allowed; see [lt_align()]). When missing, inferred from column names.
#' @param sep Separator pattern for auto-inference (default `"[._]"`).
#' @note The columns must be contiguous in the body of the table.
#' @return `x` with the spanner recorded.
#' @export
#' @examples
#' tbl = lt(iris[1:3, ])
#' # a formula gives the label (LHS) and the columns (RHS)
#' tbl |> lt_spanner(Sepal ~ Sepal.Length + Sepal.Width)
#' # or the label and the columns separately; raw HTML label (wrap in I())
#' tbl |> lt_spanner(I("<em>Petal</em>"), ~ Petal.Length + Petal.Width)
#' # infer spanners from shared prefixes
#' tbl |> lt_spanner()
#' # ... split at another separator
#' d = data.frame(`Sales:Q1` = 1:2, `Sales:Q2` = 3:4, `Cost:Q1` = 5:6, check.names = FALSE)
#' lt(d) |> lt_spanner(sep = ":")
lt_spanner = function(x, label, columns, sep = '[._]') {
  if (missing(label) && missing(columns)) {
    x$auto_span = if (identical(sep, '[._]')) TRUE else sep
    return(x)
  }
  if (inherits(label, 'formula')) {
    columns = label
    label = formula_label(label)
  }
  columns = f_cols(columns, x$data)
  x$spanners = c(x$spanners, list(list(label = label, columns = I(as.character(columns)))))
  x
}

# The LHS of a label formula: a string or I() as is, else its text (`Label`)
formula_label = function(f) {
  lhs = f[[2]]
  if (is.character(lhs) || (is.call(lhs) && identical(lhs[[1]], quote(I))))
    eval(lhs, environment(f)) else deparse(lhs)
}

#' Define row groups
#'
#' Partition rows into labeled groups. Pass column names to group by those
#' columns' values (the columns are removed from the body and rendered as
#' rowspan cells on the left). Use `sep = TRUE` to render groups as
#' full-width separator rows instead of rowspan.
#'
#' @inheritParams lt_align
#' @param ... A column name, integer position, or formula (e.g., `~col` or
#'   `~col1 + col2`) to group by column values, or named arguments of the form
#'   `"Label" = rows` for manual groups. The rows are integer indices
#'   (1-based), a logical vector, or a one-sided formula evaluated in the data
#'   (e.g., `~ len > 10`) that gives one. Groups appear in the order given, and
#'   rows in no group stay at the end. Unnamed character strings reorder
#'   previously defined groups.
#' @param sep If `TRUE`, render groups as full-width separator rows instead
#'   of the default rowspan style. Only supports a single grouping column. The
#'   default `'auto'` uses separator rows when there is a single character
#'   grouping column with any value longer than 20 characters (numeric columns
#'   always use rowspan).
#' @param sort If `TRUE` (default), sort rows by group columns so that
#'   identical group values are contiguous. Set to `FALSE` to preserve the
#'   original row order.
#' @return `x` with the row groups recorded.
#' @export
#' @examples
#' d = data.frame(
#'   arm = c("Placebo", "Placebo", "Treatment", "Treatment"),
#'   stat = c("n", "Mean", "n", "Mean"), value = c(30, 4.2, 31, 6.8)
#' )
#' # group by a column: spanning cells on the left
#' lt(d) |> lt_group(~ arm)
#' # full-width separator rows instead
#' lt(d) |> lt_group(~ arm, sep = TRUE)
#' # keep the original row order rather than sorting by group
#' lt(d[c(3, 1, 4, 2), ]) |> lt_group(~ arm, sort = FALSE)
#'
#' # manual groups: name the rows (always separator rows)
#' tbl = lt(ToothGrowth[1:6, ])
#' tbl |> lt_group("First three" = 1:3, "Last three" = 4:6)
#' # ... or give a condition on the data
#' tbl |> lt_group(Short = ~ len <= 8, Long = ~ len > 8)
#' # unnamed labels reorder the groups
#' lt(d) |> lt_group(~ arm, sep = TRUE) |> lt_group("Treatment", "Placebo")
lt_group = function(x, ..., sep = 'auto', sort = TRUE) {
  args = list(...)
  nms = names(args)
  if (!sort) x$sort = FALSE
  if (length(args) == 1 && (is.null(nms) || !nzchar(nms))) {
    col = f_cols(args[[1]], x$data)
    if (all(col %in% names(x$data))) {
      x$row_group = if (identical(sep, TRUE)) col[1] else I(col)
      if (identical(sep, FALSE)) x$auto_sep = FALSE
      return(x)
    }
  }
  if (is.null(nms) || all(!nzchar(nms))) {
    add_op(x, 'group_order', order = I(as.character(unlist(args))))
  } else {
    for (i in seq_along(args))
      x = add_op(x, 'row_group', label = nms[i],
        rows = I(group_rows(args[[i]], x$data)))
    x
  }
}

# Rows of a manual group: indices, a logical vector, or a one-sided formula
# evaluated in the data (NA counts as no match)
group_rows = function(rows, data) {
  if (inherits(rows, 'formula'))
    rows = eval(rows[[length(rows)]], data, environment(rows))
  as.integer(if (is.logical(rows)) which(rows) else rows)
}

#' Add a footnote
#'
#' Attaches a footnote `text` to a table region. Footnotes are numbered
#' automatically in the order they are added (de-duplicated by text).
#'
#' @inheritParams lt_align
#' @param text Footnote text.
#' @param where One of `'title'`, `'subtitle'`, `'column'`, `'spanner'`,
#'   `'group'`, or `'body'`.
#' @param columns Character names, integer positions, or a one-sided formula
#'   (for `'column'` or `'body'`); predicate formulas such as
#'   `~ endsWith(., "_time")` are also allowed (see [lt_align()]). For
#'   `'group'` with `match = "starts_with"`, a single prefix string.
#' @param rows Integer vector of 1-based row indices (for `'body'`; `NULL`
#'   means all rows).
#' @param match For `where = "group"`: one of `"exact"` (default),
#'   `"starts_with"`, or `"all"`.
#' @return `x` with the footnote recorded.
#' @export
#' @examples
#' d = data.frame(
#'   Arm   = c("Treatment", "Treatment", "Control", "Control"),
#'   Stat  = c("n", "Mean", "n", "Mean"),
#'   Value = c(31, 6.8, 30, 4.2),
#'   SE    = c(NA, 0.42, NA, 0.38)
#' )
#' tbl = lt(d) |>
#'   lt_group(~ Arm) |>
#'   lt_header("Study Results", "Two arms") |>
#'   lt_spanner(Summary ~ Value + SE)
#' # one footnote for each of the six locations
#' tbl |>
#'   lt_footnote("Source: simulated trial data.", "title") |>
#'   lt_footnote("Intention-to-treat population.", "subtitle") |>
#'   lt_footnote("Standard error of the mean.", "column", ~ SE) |>
#'   lt_footnote("Per-arm summary statistics.", "spanner", ~ Summary) |>
#'   lt_footnote("Received active drug.", "group", ~ Treatment) |>
#'   lt_footnote("SE is undefined for counts.", "body", ~ SE, rows = c(1, 3))
#' # match groups by prefix, or all of them; raw HTML text (wrap in I())
#' tbl |>
#'   lt_footnote("Starts with T.", "group", "T", match = "starts_with") |>
#'   lt_footnote(I("See <a href='#'>docs</a>."), "group", match = "all")
lt_footnote = function(x, text, where, columns = NULL, rows = NULL, match = NULL) {
  columns = f_cols(columns, x$data)
  loc = switch(where,
    title = list(type = 'title', group = 'title'),
    subtitle = list(type = 'title', group = 'subtitle'),
    column = list(type = 'column_labels', columns = I(as.character(columns))),
    spanner = list(type = 'column_spanners', spanners = I(as.character(columns))),
    group = {
      m = match %||% 'exact'
      if (m == 'starts_with') {
        list(type = 'row_groups', match = 'starts_with', value = as.character(columns))
      } else if (m == 'all') {
        list(type = 'row_groups', match = 'all')
      } else {
        list(type = 'row_groups', match = 'exact', values = I(as.character(columns)))
      }
    },
    body = list(type = 'body', columns = I(as.character(columns)),
      rows = if (is.null(rows)) NULL else I(as.integer(rows))),
    stop("'where' must be one of: title, subtitle, column, spanner, group, body")
  )
  x$footnotes = c(x$footnotes, list(list(text = text, location = loc)))
  x
}

#' Add a note
#'
#' Notes are rendered in the table footer below numbered footnotes.
#'
#' @inheritParams lt_align
#' @param text Note text. Wrap in [I()] to treat as raw HTML.
#' @return `x` with the note recorded.
#' @export
#' @examples
#' d = women[1:3, ]
#' # several notes; raw HTML (wrap in I())
#' lt(d) |>
#'   lt_note("Average heights and weights of American women aged 30-39.") |>
#'   lt_note(I("<b>height</b>: inches; <b>weight</b>: pounds."))
lt_note = function(x, text) {
  x$notes = c(x$notes, list(text))
  x
}

#' Set column alignment
#'
#' Override the auto-detected alignment for specific columns. By default,
#' numeric columns are right-aligned and character columns are left-aligned.
#'
#' @param x An [lt()] object.
#' @param columns Columns to select: a character vector of column names,
#'   integer positions, or a one-sided formula. A formula whose right-hand side
#'   references the pronoun `.` (the character vector of column names) is
#'   evaluated as a predicate, e.g. `~ endsWith(., "_time")` selects all columns
#'   whose names end with `_time`; otherwise the bare names on the right-hand
#'   side are used, e.g. `~ x + y`.
#' @param align One of `"left"`, `"center"`, or `"right"`.
#' @return `x` with the alignment recorded.
#' @export
#' @examples
#' d = airquality[1:3, 1:4]
#' # numbers align right by default; select columns by name or by a predicate
#' lt(d) |>
#'   lt_align(~ Wind, "center") |>
#'   lt_align(~ startsWith(., "S"), "left")
lt_align = function(x, columns, align = c('left', 'center', 'right')) {
  columns = f_cols(columns, x$data)
  align = match.arg(align)
  add_op(x, 'align', columns = I(as.character(columns)), align = align)
}

#' Format numeric columns
#'
#' Control the number of decimal places and thousands separator for numeric
#' columns. Columns passed to this function are excluded from automatic
#' formatting (see the `auto_format` argument of [lt()]). To disable auto-format
#' for a column without otherwise changing its display, call `lt_format(x,
#' ~col)` with no other arguments.
#'
#' @inheritParams lt_align
#' @param decimals Number of decimal places (default `NULL` means no change).
#' @param sig_digits Number of significant digits (e.g., `3`). Cannot be
#'   combined with `decimals`. Unlike `decimals`, which fixes the number of
#'   places after the decimal point, this targets the total number of
#'   meaningful digits, which is useful for columns spanning several orders of
#'   magnitude.
#' @param big_mark Thousands separator (e.g., `","`). `NULL` or `""` means
#'   none.
#' @param percent If `TRUE`, multiply values by 100 and append `"%"`. If
#'   `"%"`, only append `"%"` without multiplying (for values already in
#'   percent scale).
#' @param prefix String prepended to each formatted value (e.g., `"$"`).
#' @param suffix String appended to each formatted value (e.g., `" kg"`).
#' @param transform A JavaScript function as a string. It must take two
#'   arguments: the raw value and the formatted text, and return the displayed
#'   text. It is called after numeric formatting, including `prefix` and
#'   `suffix`, so it can customize any part of the display.
#' @return `x` with the formatting recorded.
#' @export
#' @examples
#' d = data.frame(
#'   item = c("A", "B", "C"),
#'   price = c(1234567.891, 98765.432, 4321.0987),
#'   share = c(0.1234, 0.0567, 0.8199),
#'   rate = c(12.34, 5.67, 81.99),
#'   mass = c(123456.7, 98765.43, 1234.567),
#'   weight = c(1250, 340.5, 89.12),
#'   amount = c(1234.5, -1234.5, 0)
#' )
#' lt(d) |>
#'   # decimals, a thousands mark, and a prefix
#'   lt_format(~ price, decimals = 2, big_mark = ",", prefix = "$") |>
#'   # percent: values are multiplied by 100; "%" only appends the sign
#'   lt_format(~ share, decimals = 1, percent = TRUE) |>
#'   lt_format(~ rate, decimals = 1, percent = "%") |>
#'   # significant digits: 123456.7 becomes 123000
#'   lt_format(~ mass, sig_digits = 3) |>
#'   lt_format(~ weight, decimals = 1, suffix = " kg") |>
#'   lt_format(~ amount, decimals = 2, big_mark = ",",
#'     transform = "(v, s) => v < 0 ? `(${s.replace(/^\\u2212/, '')})` : s")
# TODO: potential future params:
#   decimal_mark - swap "." for "," (European locales, pairs with big_mark = ".")
#   scale - multiply by a factor before display (e.g., 1e-6 for millions)
#   sign - force sign on positive values (e.g., "+1.5")
lt_format = function(
  x, columns, decimals = NULL, sig_digits = NULL, big_mark = NULL,
  percent = NULL, prefix = NULL, suffix = NULL, transform = NULL
) {
  if (!is.null(decimals) && !is.null(sig_digits))
    stop("Specify only one of 'decimals' and 'sig_digits', not both.")
  cols = as.character(f_cols(columns, x$data))
  pct = if (identical(percent, "%")) "%" else if (isTRUE(percent)) TRUE
  add_op(
    x, 'fmt_number', columns = I(cols), decimals = decimals,
    sig_digits = sig_digits, big_mark = if (nzchar(big_mark %||% '')) big_mark,
    percent = pct, prefix = prefix, suffix = suffix, transform = transform
  )
}

#' Format date/time columns
#'
#' Format date or datetime columns using JavaScript's native Date methods.
#' The underlying data should be Date or POSIXt in R (serialized as
#' `new Date(...)` for the browser). Without this, such columns are shown as
#' `YYYY-MM-DD` (dates) or `YYYY-MM-DD HH:MM:SS` (date-times) when
#' `auto_format = TRUE` in [lt()].
#'
#' @inheritParams lt_align
#' @param method A JS Date method name to call (e.g., `"toLocaleDateString"`,
#'   `"toISOString"`, `"toDateString"`, `"toLocaleString"`,
#'   `"toLocaleTimeString"`). If `NULL` (the default),
#'   `toLocaleDateString()` is used with `locale` and `options`. See
#'   \url{https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Date#instance_methods}
#'   for all available methods.
#' @param locale A BCP 47 locale string (e.g., `"en-US"`, `"de-DE"`,
#'   `"ja-JP"`). Only used when `method` is `NULL`. See
#'   \url{https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Intl#locales_argument}
#'   for details.
#' @param options A named list of
#'   [`Intl.DateTimeFormat`](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Intl/DateTimeFormat/DateTimeFormat#options)
#'   options. Common fields include `year` (`"numeric"`, `"2-digit"`), `month`
#'   (`"numeric"`, `"2-digit"`, `"long"`, `"short"`, `"narrow"`), `day`
#'   (`"numeric"`, `"2-digit"`), `hour`, `minute`, `second` (`"numeric"`,
#'   `"2-digit"`), `weekday` (`"long"`, `"short"`, `"narrow"`), and
#'   `timeZoneName` (`"long"`, `"short"`). Only used when `method` is `NULL`.
#' @note A date (without a time) is a calendar day and displays as the same day
#'   in every time zone, so do not set `timeZone` for it: `timeZone = "UTC"`
#'   would show `2024-01-14` for `2024-01-15` to a viewer east of Greenwich.
#'   A date-time is an instant and displays in the viewer's local time zone by
#'   default; set `options = list(timeZone = "UTC")` (or another zone) to show
#'   the same clock time to everyone.
#' @return `x` with the date formatting recorded.
#' @export
#' @examples
#' d = data.frame(
#'   event = c("Launch", "Update"),
#'   date = as.Date(c("2024-01-15", "2024-06-30")),
#'   time = as.POSIXct(c("2024-01-15 09:30:00", "2024-06-30 17:45:00"), tz = "UTC")
#' )
#' # locale and Intl.DateTimeFormat options, or call a JavaScript Date method
#' lt(d) |>
#'   lt_date(~ date, locale = "fr-FR", options = list(
#'     weekday = "long", day = "numeric", month = "long"
#'   )) |>
#'   lt_date(~ time, method = "toISOString")
lt_date = function(x, columns, method = NULL, locale = NULL, options = NULL) {
  cols = as.character(f_cols(columns, x$data))
  add_op(
    x, 'fmt_date', columns = I(cols), method = method,
    locale = locale, options = options
  )
}

#' Rename column labels
#'
#' Override column headers without modifying the underlying data frame.
#'
#' @inheritParams lt_align
#' @param ... Named arguments of the form `col_name = "Display Label"`. Wrap a
#'   label in [I()] to treat it as raw HTML. Alternatively, pass a single named
#'   list or named character vector mapping column names to labels, which is
#'   convenient when the labels are computed programmatically, e.g.
#'   `lt_label(x, c(mpg = "miles/gallon", cyl = "cylinders"))`, or as a single
#'   `list(names, labels)` of two parallel vectors.
#' @return `x` with the column label overrides recorded.
#' @export
#' @examples
#' d = ToothGrowth[1:3, ]
#' lt(d) |> lt_label(len = "length (mm)", dose = "dose (mg/day)")
#' # raw HTML (wrap in I())
#' lt(d) |> lt_label(len = I("length<sup>*</sup>"))
#' # a named vector or list, handy when labels are computed
#' lt(d) |> lt_label(c(len = "length (mm)", dose = "dose (mg/day)"))
#' # a list of two parallel vectors: names and labels
#' lt(d) |> lt_label(list(c("len", "dose"), c("length (mm)", "dose (mg/day)")))
lt_label = function(x, ...) {
  add_op(x, 'label', labels = name_value_args(...))
}


#' Render column cells as raw HTML
#'
#' Mark whole columns so their body cells are emitted as raw HTML instead of
#' being escaped. By default every cell is HTML-escaped (so `<`, `>`, and `&`
#' render as literal text); use this to embed links, emphasis, or other markup
#' in a column's cells.
#'
#' To emit raw HTML in other regions (title, column labels, footnotes, ...),
#' wrap the text in [I()] in the corresponding `lt_*()` function instead.
#'
#' @inheritParams lt_align
#' @param columns Columns whose cells are raw HTML: character names, integer
#'   positions, or a one-sided formula (predicate formulas such as
#'   `~ endsWith(., "_time")` are also allowed; see [lt_align()]). If missing,
#'   all columns are treated as raw HTML.
#' @return `x` with the raw-HTML columns recorded.
#' @export
#' @examples
#' d = data.frame(
#'   name = c("<a href='#a'>A</a>", "<a href='#b'>B</a>"),
#'   note = c("<b>bold</b>", "<i>italic</i>")
#' )
#' # escaped by default
#' lt(d)
#' # one column as raw HTML
#' lt(d) |> lt_html(~ name)
#' # all columns as raw HTML
#' lt(d) |> lt_html()
lt_html = function(x, columns) {
  x$html_cols = if (missing(columns)) TRUE else
    I(as.character(f_cols(columns, x$data)))
  x
}


#' Substitute cell values
#'
#' Replace `NA`, zero, or small values with display text.
#'
#' @inheritParams lt_align
#' @param columns Character names, integer positions, a one-sided formula
#'   (predicate formulas such as `~ endsWith(., "_time")` are also allowed; see
#'   [lt_align()]), or `NULL` for all.
#' @param missing Replacement for `NA` cells in these columns (e.g.,
#'   `"n/a"`). `NULL` (default) leaves them to the table-wide default, which
#'   is an em dash (`—`); see the `lt.missing` global option in [lt()].
#' @param zero Replacement for zero values (e.g., `"—"`).
#' @param small Threshold: values whose absolute value is below this are
#'   replaced by `small_text`.
#' @param small_text Text shown for values below `small` (e.g., `"<0.1"`).
#' @return `x` with the substitution recorded.
#' @export
#' @examples
#' d = data.frame(
#'   metric = c("HR", "p-value", "Events", "Rate"),
#'   value = c(0.62, 0.0003, 0, NA),
#'   other = c(NA, 0, 5, 1)
#' )
#' # all columns: custom text for NA, zero, and tiny values
#' lt(d) |> lt_sub(missing = "n/a", zero = "—", small = 0.001, small_text = "< 0.001")
#' # only chosen columns
#' lt(d) |> lt_sub(~ value, missing = "n/a")
lt_sub = function(x, columns = NULL, missing = NULL, zero = NULL,
                  small = NULL, small_text = NULL) {
  columns = f_cols(columns, x$data)
  cols = if (!is.null(columns)) I(as.character(columns))
  add_op(x, 'sub', columns = cols, missing = missing, zero = zero,
    small = small, small_text = small_text)
}

#' Indent rows
#'
#' Add hierarchical indentation to the first column of specified rows.
#'
#' @inheritParams lt_align
#' @param rows Integer vector of 1-based row indices to indent.
#' @param level Indent level (default 1). Each level adds one unit of
#'   left padding.
#' @return `x` with the indentation recorded.
#' @export
#' @examples
#' d = data.frame(
#'   label = c("Any AE", "Cardiac", "Tachycardia", "GI", "Nausea"),
#'   n = c(45, 30, 15, 20, 12)
#' )
#' # one level
#' lt(d) |> lt_indent(c(2, 4))
#' # nested: rows by position, each with its level
#' lt(d) |> lt_indent(c(2, 4), level = 1) |> lt_indent(c(3, 5), level = 2)
lt_indent = function(x, rows, level = 1) {
  add_op(x, 'indent', rows = I(as.integer(rows)), level = as.integer(level))
}

#' Merge columns
#'
#' Combine values from multiple columns into a single display column using
#' a pattern. Source columns (all except the first) are hidden by default.
#'
#' @inheritParams lt_align
#' @param columns Character names, integer positions, or a one-sided formula
#'   (predicate formulas such as `~ endsWith(., "_time")` are also allowed; see
#'   [lt_align()]).
#'   The first column is the target (receives merged content); the rest are
#'   sources.
#' @param pattern A glue-style template using `\{1\}`, `\{2\}`, etc. to refer
#'   to columns by position. Wrap sections in `<<` and `>>` for conditional
#'   NA handling: `"\{1\}<< (\{2\})>>"` drops the wrapped portion when any
#'   referenced value is missing/empty. If `NULL`, columns are concatenated
#'   separated by spaces.
#' @param hide If `TRUE` (default), source columns (all but the first) are
#'   automatically hidden.
#' @return `x` with the merge recorded.
#' @export
#' @examples
#' d = data.frame(
#'   stat = c("Mean", "SD", "Median"),
#'   value = c(4.2, 1.1, 3.9),
#'   lo = c(2.0, 0.5, NA),
#'   hi = c(6.4, 1.7, NA)
#' )
#' # drop the parenthesized part when a value is missing; the source columns
#' # (all but the first) are hidden
#' lt(d) |> lt_merge(~ value + lo + hi, pattern = "{1}<< ({2}, {3})>>")
#' # keep the source columns visible
#' lt(d) |> lt_merge(~ value + lo, hide = FALSE)
lt_merge = function(x, columns, pattern = NULL, hide = TRUE) {
  columns = as.character(f_cols(columns, x$data))
  if (length(columns) < 2) stop('lt_merge() requires at least 2 columns')
  add_op(x, 'merge', columns = I(columns), pattern = pattern, hide = hide)
}

#' Style cells
#'
#' Apply CSS styling to specific cells. Target cells by column, row, or both.
#' When `test` is provided, styles are applied conditionally based on cell
#' values (evaluated in JavaScript).
#'
#' @inheritParams lt_align
#' @param columns Character names, integer positions, a one-sided formula
#'   (predicate formulas such as `~ endsWith(., "_time")` are also allowed; see
#'   [lt_align()]), or `NULL` for all.
#' @param rows Integer vector of 1-based row indices (or `NULL` for all). With
#'   `rows` but no `columns` or `test`, the CSS applies to the whole row (its
#'   `<tr>`), and cells can still override it.
#' @param test A JavaScript function as a string (e.g., `"v => v < 0"`) that
#'   receives the raw cell value and returns `true` to apply the style. When
#'   `NULL`, the style applies unconditionally.
#' @param class CSS class name(s) to add to matching cells. Define the
#'   corresponding rules in an external stylesheet via [lt_css()].
#' @param bold Logical: apply bold weight?
#' @param italic Logical: apply italic style?
#' @param color Text color (any CSS color value, e.g., `"red"`, `"#06c"`).
#' @param bg Background color.
#' @param ... Additional CSS properties as named arguments. Names can be
#'   camelCase (e.g., `borderLeft`) or quoted dash-case (e.g.,
#'   `` `border-left` ``). Values are CSS strings.
#' @return `x` with the style recorded.
#' @export
#' @examples
#' d = trees[1:4, ]
#' # inline styles on chosen rows and columns, plus any CSS property
#' lt(d) |>
#'   lt_style(~ Girth, rows = 1, bold = TRUE, italic = TRUE, color = "#06c") |>
#'   lt_style(~ Height, bg = "#ffd", borderBottom = "2px solid red")
#' # all cells, when columns is omitted
#' lt(d) |> lt_style(color = "gray")
#' # a JavaScript test picks the cells; a class keeps the rules in lt_css()
#' lt(d) |>
#'   lt_style(~ Girth, test = "v => v > 8.5", class = "high") |>
#'   lt_css(.high = list(background = "#cfc"))
lt_style = function(x, columns = NULL, rows = NULL, test = NULL, class = NULL,
                    bold = NULL, italic = NULL, color = NULL, bg = NULL, ...) {
  columns = f_cols(columns, x$data)
  css = character()
  if (isTRUE(bold))   css = c(css, 'font-weight:bold')
  if (isTRUE(italic)) css = c(css, 'font-style:italic')
  if (!is.null(color)) css = c(css, paste0('color:', color))
  if (!is.null(bg))    css = c(css, paste0('background:', bg))
  dots = list(...)
  for (nm in names(dots)) {
    css = c(css, paste0(camel2dash(nm), ':', dots[[nm]]))
  }
  css = if (length(css)) paste(css, collapse = ';')
  if (is.null(css) && is.null(class)) return(x)
  add_op(x, 'style',
    columns = if (!is.null(columns)) I(as.character(columns)),
    rows = if (!is.null(rows)) I(as.integer(rows)),
    test = test, class = class, css = css)
}

#' Color cells by value
#'
#' Fill the background of numeric cells with a color from a continuous scale,
#' like `gt::data_color()`. Each value is mapped to a position between the low
#' and high end of the domain, and its color is interpolated between the
#' palette colors. Cells that are not finite numbers (such as `NA`) are left
#' unfilled.
#'
#' @inheritParams lt_align
#' @param columns Character names, integer positions, or a one-sided formula
#'   (see [lt_align()]) of the numeric columns to color.
#' @param palette Two or more colors (names or hex codes) spread evenly over the
#'   domain, from low to high. A single color is used as the high end, with
#'   white as the low end.
#' @param domain A numeric vector `c(low, high)`: the values that get the first
#'   and last palette colors (values outside are clamped). If `NULL` (the
#'   default), each column uses its own range; give a domain to share one scale
#'   across columns.
#' @param contrast If `TRUE` (the default), set the text color of each filled
#'   cell to black or white, whichever is more legible on its background. Use
#'   `FALSE` to leave the text color alone and set it yourself with [lt_style()]
#'   or [lt_css()].
#' @return `x` with the coloring recorded.
#' @export
#' @examples
#' d = data.frame(a = c(-2, 0, 2), b = c(-1, 1, 3), c = c(10, 20, NA))
#' # one shared diverging scale for a and b; c has its own range (NA stays
#' # unfilled), and a single color is the high end
#' lt(d) |>
#'   lt_color(~ a + b, c("steelblue", "white", "tomato"), domain = c(-3, 3)) |>
#'   lt_color(~ c, "navy")
#' # dark fills get white text automatically; contrast = FALSE turns that off
#' lt(d) |> lt_color(~ a, c("white", "navy"), contrast = FALSE)
lt_color = function(
  x, columns, palette = c('white', '#fc8d59'), domain = NULL, contrast = TRUE
) {
  columns = f_cols(columns, x$data)
  if (length(palette) == 1) palette = c('white', palette)
  pal = grDevices::rgb(t(grDevices::col2rgb(palette)), maxColorValue = 255)
  add_op(x, 'color', columns = I(as.character(columns)), palette = I(pal),
    domain = if (!is.null(domain)) I(as.numeric(domain)),
    contrast = if (!isTRUE(contrast)) FALSE)
}

#' Add summary rows
#'
#' Append rows that summarize the data: one after each group, a grand summary
#' for the whole table, or both. A summary is whatever `fn` computes from a data
#' frame, so a sum, a weighted mean, or a count are all the same call.
#'
#' Summary rows are shown in bold. A group summary closes its group. The grand
#' summary sits at the bottom of the table. In an interactive table (see
#' [lt_interactive()]), summary rows are not sorted, filtered, or counted as
#' matches: a group summary follows its group's rows through sorting and
#' disappears with the group when a filter removes all of its rows, while the
#' grand summary stays put. The values are computed once, from all rows, and do
#' not change as the table is filtered.
#'
#' Call `lt_summary()` before functions that refer to rows by position
#' (e.g., [lt_style()] with `rows`), because summary rows shift the positions of
#' the rows after them. Combine it with [lt_group()] on the same column as `by`
#' so that each group's rows stay together.
#'
#' @inheritParams lt_align
#' @param fn A function (or its name, such as `"sum"` or `"max"`) of one column
#'   that returns its summary, applied to each column in `cols`; or a named list
#'   of such functions, one per column. It is called with `na.rm = TRUE` when it
#'   accepts that argument. Give exactly one of `fn` and `data_fn`.
#' @param cols The columns that `fn` summarizes, when it is a single function.
#'   Numeric columns by default.
#' @param by A column name or one-sided formula (e.g., `~grp`) to summarize
#'   each group of. Leave it `NULL` for a grand summary only.
#' @param label The text of a group summary row, shown in `label_col`. By
#'   default, the capitalized name of `fn` if it is a name (e.g., `"Sum"`), else
#'   `"Subtotal"` (`"Total"` without `by`).
#' @param grand The text of the grand summary row at the bottom; `FALSE` for
#'   none. With `by`, `"Total"` by default. Without `by`, the one summary row is
#'   the grand row, labeled `label`.
#' @param label_col The column that shows `label` and `grand`; the first
#'   column other than `by` by default.
#' @param data_fn A function that takes a data frame (the rows of one group, or
#'   of the whole table) and returns the summary values as a named list or data
#'   frame of one row. Columns it does not return are left empty. Use this to
#'   combine several columns, e.g., a weighted mean.
#' @return `x` with the summary rows added.
#' @export
#' @examples
#' d = data.frame(
#'   grp = c("A", "A", "B", "B"), item = c("x", "y", "x", "y"),
#'   n = c(10, 30, 20, 40), rate = c(0.12, 0.34, 0.56, 0.78)
#' )
#' # a function (or its name) for every numeric column, after each group + total
#' lt(d) |> lt_group(~ grp, sep = TRUE) |> lt_summary("sum", by = ~ grp)
#' # a grand summary only, with a different function per column
#' lt(d) |> lt_summary(list(n = sum, rate = "mean"))
#' # chosen columns, custom labels, shown in a chosen column; no grand row
#' lt(d) |> lt_summary(
#'   "max", ~ n, by = ~ grp, label = "Peak", grand = FALSE, label_col = "item"
#' )
#' # a function of the whole data frame, for a weighted mean
#' total = function(x) list(n = sum(x$n), rate = weighted.mean(x$rate, x$n))
#' lt(d) |>
#'   lt_summary(data_fn = total, by = ~ grp, grand = "All") |>
#'   lt_group(~ grp, sep = TRUE) |>
#'   lt_format(~ rate, percent = TRUE, decimals = 1)
lt_summary = function(
  x, fn = NULL, cols = NULL, by = NULL,
  label = NULL, grand = NULL, label_col = NULL, data_fn = NULL
) {
  d = x$data
  by = f_cols(by, d)
  if (is.null(fn) == is.null(data_fn))
    stop("Give exactly one of 'fn' and 'data_fn'")
  if (length(by) > 1) stop("'by' must be a single column")
  if (any(vapply(x$ops, function(op) identical(op$type, 'summary'), NA)))
    stop('lt_summary() can be called only once per table')
  # defaults: the capitalized name of fn, else Subtotal (Total without `by`)
  name = if (is.character(fn)) sub('^(.)', '\\U\\1', fn, perl = TRUE)
  label = label %||% name %||% if (is.null(by)) 'Total' else 'Subtotal'
  grand = if (!isFALSE(grand)) grand %||% if (is.null(by)) label else 'Total'
  label_col = label_col %||% setdiff(names(d), by)[1]
  if (!is.null(fn)) data_fn = col_summary_fn(d, fn, cols)
  # one all-NA row of d's types, holding the summary values, label, and group g
  row = function(part, lab, g = NA) {
    r = d[NA_integer_, , drop = FALSE]
    r[[label_col]] = lab
    v = data_fn(part)
    r[names(v)] = v  # fn's values win if they name label_col
    if (!is.null(by)) r[[by]] = g
    r
  }
  # addNA() keeps rows whose group is NA; empty parts (unused factor levels) go
  parts = if (is.null(by)) list(d) else Filter(nrow, split(d, addNA(d[[by]])))
  out = if (is.null(by)) d else do.call(rbind, lapply(parts, function(p) {
    rbind(p, row(p, label, p[[by]][1]))
  }))
  # each block ends with its summary row
  idx = if (!is.null(by)) cumsum(vapply(parts, nrow, 1L) + 1L)
  if (!is.null(grand)) out = rbind(out, row(d, grand))
  rownames(out) = NULL
  x$data = out
  # summary rows work best as subtotals: group by `by` unless already grouped
  grouped = !is.null(x$row_group) ||
    any(vapply(
      x$ops, function(op) op$type %in% c('row_group', 'group_order'), NA
    ))
  if (!is.null(by) && !grouped) x = lt_group(x, by)
  add_op(x, 'summary', by = by, rows = if (length(idx)) I(unname(idx)),
    grand = if (!is.null(grand)) nrow(out))
}

# A function or its name -> function of a column, with na.rm = TRUE if it
# accepts it
column_fn = function(f) {
  f = match.fun(f)
  # generics such as mean() only list `...`, which passes na.rm on
  narm = any(c('na.rm', '...') %in% names(formals(args(f))))
  function(v) if (narm) f(v, na.rm = TRUE) else f(v)
}

# fn (one function, or a named list per column) -> data-level function of a part
col_summary_fn = function(d, fn, cols = NULL) {
  if (is.list(fn)) {
    if (!is.null(cols)) stop("'cols' is only for a single 'fn'")
  } else {
    cols = f_cols(cols, d) %||% names(Filter(is.numeric, d))
    fn = set_names(rep(list(fn), length(cols)), cols)
  }
  if (!all(names(fn) %in% names(d))) stop("'fn' names must be column names")
  fns = lapply(fn, column_fn)
  function(part) Map(function(f, nm) f(part[[nm]]), fns, names(fns))
}

#' Set column and table widths
#'
#' @inheritParams lt_align
#' @param ... Named arguments of the form `col_name = "width"` set the
#'   widths of individual columns. A single unnamed scalar sets the width
#'   of the whole table. Widths can be any CSS value (e.g., `"100px"`,
#'   `"20%"`, `"8em"`). The column widths can instead be given as a single
#'   `list(names, widths)` of two parallel vectors.
#' @return `x` with the widths recorded.
#' @export
#' @examples
#' d = trees[1:3, ]
#' # an unnamed value sets the whole table's width; named ones set columns (any
#' # CSS unit)
#' lt(d) |> lt_width("60%", Girth = "40%", Height = "5em")
#' # a list of two parallel vectors: names and widths
#' lt(d) |> lt_width(list(c("Girth", "Height"), c("8em", "50px")))
lt_width = function(x, ...) {
  args = name_value_args(...)
  nms = names(args)
  named = if (is.null(nms)) rep(FALSE, length(args)) else nzchar(nms)
  widths = args[named]
  table = args[!named]
  if (length(table) > 1)
    stop('Only one unnamed argument (the table width) is allowed.')
  add_op(x, 'width', widths = if (length(widths)) widths,
    table = if (length(table)) table[[1]])
}


#' Move columns
#'
#' Rearrange column display order without modifying the data frame.
#'
#' @inheritParams lt_align
#' @param after Column name or integer position after which to place the
#'   moved columns. Use `NULL` to move to the start.
#' @return `x` with the column move recorded.
#' @export
#' @examples
#' tbl = lt(airquality[1:3, ])
#' # after a column (by name or position)
#' tbl |> lt_move(~ Month + Day, after = "Ozone")
#' # to the front
#' tbl |> lt_move(~ Temp, after = NULL)
lt_move = function(x, columns, after = NULL) {
  columns = f_cols(columns, x$data)
  if (is.numeric(after)) after = names(x$data)[after]
  add_op(x, 'move', columns = I(as.character(columns)),
    after = if (!is.null(after)) as.character(after))
}

#' Hide columns
#'
#' Drop columns from the rendered table without removing them from the data.
#' The values still travel to the client in the spec, so they remain available
#' to things that read the whole row, such as an interactive table's row detail
#' (see the `detail` argument of [lt_interactive()]).
#'
#' @inheritParams lt_align
#' @return `x` with the hidden columns recorded.
#' @export
#' @examples
#' tbl = lt(esoph[1:3, ]) |> lt_hide(~ ncases + ncontrols)
#' tbl
#' # the hidden data still reaches the row detail
#' tbl |> lt_interactive(detail = ~ ncases + ncontrols)
lt_hide = function(x, columns) {
  columns = f_cols(columns, x$data)
  add_op(x, 'hide', columns = I(as.character(columns)))
}


# Resolve one error-bar series to c(value, lower, upper) column names. Formula
# `value ~ lower + upper`, or length-3 names / positions.
eb_triple = function(columns, data) {
  if (inherits(columns, 'formula') && length(columns) == 3)
    c(all.vars(columns[[2]]), f_cols(columns, data))
  else as.character(f_cols(columns, data))
}

# Per-series colors + legend labels for lt_dotplot() and lt_errorbar():
# `color = TRUE` uses the palette, a character vector is recycled, `FALSE`/`NULL`
# is monochrome. `labels` default to series names when colored. Returns list of
# `colors` and `labels` (either may be NULL).
plot_colors = function(color, labels, names) {
  n = length(names)
  colors = if (isTRUE(color)) rep_len(grDevices::palette(), n)
    else if (is.character(color)) rep_len(color, n)
  if (!is.null(labels)) {
    labels = as.character(labels)
    if (length(labels) != n)
      stop('`labels` must have one entry per series (', n, ').')
  } else if (!is.null(colors)) labels = names
  list(colors = colors, labels = labels)
}

# Parse a plot's `width`: a number is fixed px; a CSS width ("100%") or
# `list(min =, width =)` auto-fits the column. Returns `width` (min / starting
# px, `default` if unset) and `fit` (CSS width or NULL).
plot_width = function(width, default) {
  if (is.numeric(width)) return(list(width = width, fit = NULL))
  if (is.list(width)) {
    if (is.null(width$width))
      stop("a list `width` needs a `width`, e.g. list(min = 200, width = '100%').")
    return(list(width = width$min %||% default, fit = as.character(width$width)))
  }
  list(width = default, fit = as.character(width))
}

# Shared plot scale: `limits`, else range of finite values in `cols` ([0, 1] if
# none).
plot_limits = function(limits, data, cols) {
  if (!is.null(limits)) return(limits)
  v = unlist(data[cols], use.names = FALSE); v = v[is.finite(v)]
  if (length(v)) range(v) else c(0, 1)
}

# Shared setup for lt_dotplot()/lt_errorbar(): draw into `target` (first shown
# column, or new `into` column). If `hide`, hide `src` columns except target.
# Label target with `shown` names joined when several.
plot_setup = function(x, into, src, shown, hide) {
  target = if (is.null(into)) shown[1] else into
  if (!is.null(into) && !into %in% names(x$data))
    x = add_op(x, 'add_col', column = into)
  if (hide && length(hid <- setdiff(src, target)))
    x = add_op(x, 'hide', columns = I(hid))
  if (length(shown) > 1)
    x = add_op(x, 'label',
      labels = set_names(list(paste(shown, collapse = ' / ')), target))
  x
}

#' Draw an inline error-bar plot in a column
#'
#' Render a numeric column's cells as a small inline SVG: a point at the
#' estimate and a horizontal bar (with end caps) from the lower to the upper
#' bound, drawn on a scale shared across the column so rows are comparable at a
#' glance (handy for
#' a forest plot of effect sizes with confidence intervals). It is lightweight:
#' only the numbers travel to the client, and the SVG is drawn in the browser —
#' so for an interactive table ([lt_interactive()]) only the rows on the current
#' page are drawn.
#'
#' Several series can share one cell: pass one triple per series and each row
#' shows one point-and-bar per series, stacked vertically on the same shared
#' scale (e.g. a risk difference for each of several treatment arms). Color the
#' series and a legend is drawn in the footer, as for [lt_dotplot()].
#'
#' @inheritParams lt_align
#' @param ... One or more error-bar series, each naming the point estimate, the
#'   lower bound, and the upper bound, in that order: either a two-sided formula
#'   `value ~ lower + upper` (estimate on the left, bounds on the right) or a
#'   length-3 character vector / integer positions `c(value, lower, upper)`.
#'   Give several to stack several series per cell. The plot is drawn in the
#'   first series' `value` column's cells, or into `into` when given.
#' @param limits Numeric `c(min, max)` for the shared horizontal scale. Defaults
#'   to the range of all the columns' finite values. Values outside the scale
#'   are clamped to the edges.
#' @param ref Optional value at which to draw a vertical reference line (e.g.
#'   `0` for a risk difference, `1` for an odds ratio).
#' @param into Optional name of a dedicated column to draw the plot into,
#'   instead of the first series' value column. The series columns (`...`) are
#'   still read for their values and stay visible unless `hide` drops them, so
#'   you can show every value column as text *and* a plot in its own column. A
#'   column of this name is created when it does not already exist (added as a
#'   new, extra column -- use [lt_move()] to position it). When `NULL`
#'   (default), the plot is drawn into the first series' value column.
#' @param width,height Pixel size of each cell's SVG. `width` may instead be a
#'   relative CSS width such as `"100%"` or `"80%"`, in which case the plot
#'   auto-fits its column: it takes that fraction of the column's width and is
#'   redrawn when the width changes (e.g. the window or a column is resized),
#'   never shrinking below the default pixel width. Use `list(min =, width =)`
#'   to set that minimum explicitly, e.g. `list(min = 200, width = "100%")`.
#'   `height` defaults to a size that fits the number of series (taller for
#'   more).
#' @param hide If `TRUE` (default), the columns the plot reads are hidden, since
#'   their values are drawn into it: all but the one holding the plot, or --
#'   when `into` names a separate target column -- all of them. Set to `FALSE`
#'   to keep them visible.
#' @param axis Draw a shared horizontal axis (a baseline with tick marks and
#'   labels at "nice" round values) in the table footer under the plot column,
#'   plus faint vertical gridlines inside each cell at the same tick positions
#'   to help read the bars. `TRUE` draws the axis; a character string draws the
#'   axis with that string as a caption below it (e.g. `"Risk difference"`);
#'   `FALSE` (default) draws no axis.
#' @param color Series colors. `FALSE` (default) draws every series in one
#'   default color; `TRUE` assigns colors from the current palette
#'   ([grDevices::palette()]); a character vector of CSS colors sets them
#'   explicitly (recycled to the number of series). When colored, a legend is
#'   drawn below the plot in the footer.
#' @param labels Legend labels, one per series, used when colored. Defaults to
#'   the series' value-column names.
#' @return `x` with the error-bar column recorded.
#' @export
#' @examples
#' d = data.frame(
#'   term = c("A", "B", "C"), est = c(0.2, -0.1, 0.4),
#'   lo = c(0.0, -0.3, 0.1), hi = c(0.4, 0.1, 0.7)
#' )
#' # estimate (LHS) and bounds (RHS) draw into the estimate column, with a
#' # reference line, a captioned axis, a fixed scale, and a taller plot
#' lt(d) |> lt_errorbar(
#'   est ~ lo + hi, ref = 0, axis = "Effect", limits = c(-0.5, 1), height = 24
#' )
#' # a dedicated column, keeping the value columns visible as text
#' lt(d) |> lt_errorbar(est ~ lo + hi, into = "forest", hide = FALSE)
#' # fit the plot to its column (resizes with it)
#' lt(d) |> lt_errorbar(est ~ lo + hi, into = "forest", width = "100%")
#' # several series per cell, colored, with a legend
#' d2 = data.frame(
#'   term = c("A", "B"), e1 = c(0.2, 0.4), l1 = c(0, 0.2), u1 = c(0.4, 0.6),
#'   e2 = c(-0.1, 0.1), l2 = c(-0.3, -0.1), u2 = c(0.1, 0.3)
#' )
#' lt(d2) |> lt_errorbar(
#'   e1 ~ l1 + u1, e2 ~ l2 + u2, ref = 0, color = TRUE,
#'   labels = c("Drug A", "Drug B")
#' )
#' # explicit colors
#' lt(d2) |> lt_errorbar(
#'   e1 ~ l1 + u1, e2 ~ l2 + u2, color = c("#d7191c", "#2c7bb6")
#' )
lt_errorbar = function(
  x, ..., limits = NULL, ref = NULL, into = NULL, width = 160, height = NULL,
  hide = TRUE, axis = FALSE, color = FALSE, labels = NULL
) {
  series = list(...)  # one triple per series
  if (length(series) == 0)
    stop('supply at least one error-bar series, e.g. `value ~ lower + upper`.')
  trip = lapply(series, function(s) {
    t = eb_triple(s, x$data)
    if (length(t) != 3)
      stop('each error-bar series must name exactly three columns: ',
           'value, lower, upper.')
    t
  })
  vals = vapply(trip, `[`, character(1), 1L)
  los = vapply(trip, `[`, character(1), 2L)
  his = vapply(trip, `[`, character(1), 3L)
  n = length(vals)
  all_cols = unlist(trip, use.names = FALSE)
  limits = plot_limits(limits, x$data, all_cols)
  cl = plot_colors(color, labels, vals)
  # taller cell for more series (~9px each)
  if (is.null(height)) height = if (n > 1) n * 9 + 4 else 16
  w = plot_width(width, 160)
  x = plot_setup(x, into, all_cols, vals, hide)
  add_op(x, 'errorbar', columns = I(vals), lowers = I(los), uppers = I(his),
    into = into,
    colors = if (!is.null(cl$colors)) I(cl$colors),
    labels = if (!is.null(cl$labels)) I(cl$labels),
    min = limits[1], max = limits[2], ref = ref, width = w$width, fit = w$fit,
    height = height,
    axis = if (isTRUE(axis) || is.character(axis)) TRUE,
    axis_label = if (is.character(axis)) axis)
}

#' Draw an inline sparkline in a column
#'
#' Render a per-row series of numbers as a small inline SVG line or bar chart (a
#' sparkline). The series for each row can come from a single list-column (each
#' element a numeric vector) or from several numeric columns read across the
#' row. Like [lt_errorbar()], it is lightweight: only the numbers travel to the
#' client and the SVG is drawn in the browser, so an interactive table
#' ([lt_interactive()]) draws only the rows on the current page.
#'
#' @inheritParams lt_align
#' @param columns The column(s) holding each row's series. Either a single
#'   list-column (a one-sided formula `~ col`, a name, or a position) whose
#'   cells are numeric vectors, or several numeric columns (`~ a + b + c`) whose
#'   values are read left to right as the series. The sparkline is drawn in the
#'   first column's cells.
#' @param type `"line"` (default) for a line chart or `"bar"` for a bar chart.
#' @param limits Numeric `c(min, max)` for a shared vertical scale across all
#'   rows (so rows are comparable). The default (`NULL`) scales each row to its
#'   own range.
#' @param color CSS color for the line or bars (defaults to the stylesheet's).
#' @param width,height Pixel size of each cell's SVG. `width` may instead be a
#'   relative CSS width (e.g. `"100%"`), or `list(min =, width =)`, to auto-fit
#'   the column (see [lt_errorbar()]).
#' @param hide If `TRUE` (default) and the series spans several columns, those
#'   columns after the first are hidden (their values are drawn into the plot);
#'   set to `FALSE` to keep them visible. Has no effect for a single
#'   list-column.
#' @return `x` with the sparkline column recorded.
#' @export
#' @examples
#' # a list-column: each cell is a numeric vector
#' d = data.frame(city = c("A", "B", "C"))
#' d$temp = list(c(3, 5, 8, 6, 9), c(1, 2, 2, 4, 3), c(7, 6, 5, 6, 8))
#' lt(d) |> lt_sparkline(~ temp)
#' # bars, a color, a shared vertical scale (so rows are comparable), and a size
#' lt(d) |> lt_sparkline(
#'   ~ temp, type = "bar", color = "#4caf50", limits = c(0, 10),
#'   width = 200, height = 30
#' )
#' # several columns read across the row (later ones hidden, or kept visible)
#' m = data.frame(name = c("X", "Y"), q1 = c(2, 5), q2 = c(4, 3), q3 = c(6, 7))
#' lt(m) |> lt_sparkline(~ q1 + q2 + q3)
#' lt(m) |> lt_sparkline(~ q1 + q2 + q3, hide = FALSE)
lt_sparkline = function(
  x, columns, type = c('line', 'bar'), limits = NULL, color = NULL,
  width = 120, height = 20, hide = TRUE
) {
  type = match.arg(type)
  cols = as.character(f_cols(columns, x$data))
  if (length(cols) < 1) stop('`columns` must name at least one column.')
  if (hide && length(cols) > 1) x = add_op(x, 'hide', columns = I(cols[-1]))
  w = plot_width(width, 120)
  add_op(x, 'sparkline', columns = I(cols), kind = type, color = color,
    min = limits[1], max = limits[2], width = w$width, fit = w$fit,
    height = height)
}

#' Draw an inline dot plot in a column
#'
#' Render each row's values across one or more columns as inline dots on a
#' shared horizontal scale: N columns give N dots per row, laid out by value. It
#' is lightweight like [lt_errorbar()] and [lt_sparkline()] -- only the numbers
#' travel to the client and the SVG is drawn in the browser, so an interactive
#' table ([lt_interactive()]) draws only the rows on the current page.
#'
#' Since the cell shows every named column, the column header defaults to all
#' their names joined by `" / "` (e.g. `"Before / After"`); override it with a
#' later [lt_label()] on that column.
#'
#' @inheritParams lt_align
#' @inheritParams lt_errorbar
#' @param columns The value column(s): one dot is drawn per column, read left to
#'   right across the row, all on a scale shared across the columns. The plot is
#'   drawn in the first column's cells, or into `into` when given. A one-sided
#'   formula (`~ a + b + c`), names, or integer positions.
#' @param stagger If `TRUE`, spread the dots onto separate vertical tracks (one
#'   per column) instead of a single baseline, so near-equal values do not
#'   overlap. The vertical position is only cosmetic separation; the value is
#'   still read horizontally. The cell is made taller to fit the tracks (unless
#'   `height` is set). `FALSE` (default) draws all dots on one line.
#' @param width,height Pixel size of each cell's SVG. `width` may instead be a
#'   relative CSS width (e.g. `"100%"`), or `list(min =, width =)`, to auto-fit
#'   the column (see [lt_errorbar()]). `height` defaults to a size that fits the
#'   tracks when `stagger` is set, else a single line.
#' @return `x` with the dot-plot column recorded.
#' @export
#' @examples
#' d = data.frame(
#'   group = c("A", "B", "C"), before = c(3, 5, 4), after = c(6, 7, 4.1)
#' )
#' # one dot per column, colored with a legend, a captioned axis, and separate
#' # tracks so near-equal values (group C) do not overlap
#' lt(d) |> lt_dotplot(~ before + after, color = TRUE, axis = "Score", stagger = TRUE)
#' # custom colors and labels, a fixed scale with no axis, a custom size
#' lt(d) |> lt_dotplot(
#'   ~ before + after, color = c("#999", "#1a9641"),
#'   labels = c("Baseline", "Follow-up"), limits = c(0, 10), axis = FALSE,
#'   width = 200, height = 20
#' )
#' # a dedicated column, keeping the value columns visible as text
#' lt(d) |> lt_dotplot(~ before + after, into = "plot", hide = FALSE)
lt_dotplot = function(
  x, columns, limits = NULL, color = FALSE, labels = NULL, stagger = FALSE,
  into = NULL, width = 160, height = NULL, hide = TRUE, axis = TRUE
) {
  cols = as.character(f_cols(columns, x$data))
  n = length(cols)
  if (n < 1) stop('`columns` must name at least one column.')
  limits = plot_limits(limits, x$data, cols)
  cl = plot_colors(color, labels, cols)
  colors = cl$colors; labels = cl$labels
  # staggered: ~9px track per column (as in lt_errorbar); else single line
  if (is.null(height)) height = if (stagger && n > 1) n * 9 + 4 else 16
  w = plot_width(width, 160)
  x = plot_setup(x, into, cols, cols, hide)
  add_op(x, 'dotplot', columns = I(cols), into = into,
    colors = if (!is.null(colors)) I(colors),
    labels = if (!is.null(labels)) I(labels),
    stagger = if (isTRUE(stagger)) TRUE,
    min = limits[1], max = limits[2], width = w$width, fit = w$fit,
    height = height,
    axis = if (isTRUE(axis) || is.character(axis)) TRUE,
    axis_label = if (is.character(axis)) axis)
}

#' Attach custom CSS
#'
#' Add user-supplied stylesheets or inline rules that render after the
#' built-in CSS, so rules can override the defaults. Inline rules are scoped to
#' the table; stylesheets are page-wide, as usual.
#'
#' @inheritParams lt_align
#' @param ... Unnamed arguments are stylesheet paths or URLs. A bare
#'   filename (no directory component) that does not exist in the working
#'   directory is resolved against the stylesheets shipped with lt, so
#'   e.g. `lt_css(x, "lt-plot.css")` adds the stylesheet for inline plots.
#'
#'   Named arguments define inline CSS rules that apply to this table only (other
#'   tables on the page are unaffected). Names
#'   are selectors (e.g., `.high`, `td.highlight`) and values are either a
#'   CSS string or a named list of properties:
#'   `lt_css(x, .high = "background: #eee")` or
#'   `lt_css(x, .high = list(background = "#eee"))`. The selectors and rules can
#'   also be given as a single `list(selectors, rules)` of two parallel vectors
#'   (see [lt_label()]).
#' @return `x` with the stylesheets recorded.
#' @export
#' @examples
#' d = trees[1:4, ]
#' # rules for this table only: a selector and a CSS string or list
#' lt(d) |>
#'   lt_style(~ Girth, test = "v => v > 8.5", class = "high") |>
#'   lt_css(.high = list(background = "#cfc", fontWeight = "bold"), td = "color: #06c")
#' # a stylesheet (here one shipped with lt)
#' lt(d) |> lt_css("lt-plot.css")
lt_css = function(x, ...) {
  args = name_value_args(...)
  nms = names(args)
  named = if (!is.null(nms)) nms != ""
  if (length(named) && any(named)) {
    rules = character()
    for (i in which(named)) {
      sel = nms[i]
      val = args[[i]]
      if (is.list(val))
        val = paste0(camel2dash(names(val)), ': ', val, ';', collapse = ' ')
      rules = c(rules, sprintf('  %s { %s }', sel, val))
    }
    x$rules = c(x$rules, rules)
    args = args[!named]
  }
  paths = unlist(args, use.names = FALSE)
  if (length(paths)) x$css = c(x$css, vapply(
    as.character(paths), resolve_css, character(1), USE.NAMES = FALSE
  ))
  x
}

#' Set attributes on the table's container
#'
#' Set arbitrary HTML attributes on the `<div class="lt-wrap">` that wraps the
#' rendered table (e.g. `style`, `id`, `data-*`). A `class` is appended to the
#' base `lt-wrap` class rather than replacing it, and accumulates across repeated
#' calls. Common uses are scoping custom CSS (e.g. attached with [lt_css()]) to
#' this table alone, or giving the container a fixed width.
#'
#' @inheritParams lt_align
#' @param ... Named HTML attributes for the container, e.g. `class = "striped"`,
#'   `style = "width:800px"`, `id = "tbl1"`. The names and values can also be
#'   given as a single `list(names, values)` of two parallel vectors (see
#'   [lt_label()]).
#' @return `x` with the container attributes recorded.
#' @export
#' @examples
#' tbl = lt(women[1:3, ])
#' tbl |> lt_wrap(style = "width: 300px;", class = "my-table")
lt_wrap = function(x, ...) {
  attrs = name_value_args(...)
  if (length(attrs) == 0) return(x)
  prev = if (is.null(x$wrap)) list() else x$wrap
  # append class to earlier lt_wrap() class (JS prepends `lt-wrap`); others overwrite
  if (!is.null(attrs$class) && !is.null(prev$class))
    attrs$class = paste(prev$class, attrs$class)
  prev[names(attrs)] = attrs
  x$wrap = prev
  x
}

# URL or existing file used as-is (relative path stays relative, for
# portability). Bare filename not in working dir resolves to bundled stylesheets.
resolve_css = function(p) {
  if (is_url(p) || file.exists(p)) return(p)
  if (basename(p) == p) {
    f = asset_path(p)
    if (file.exists(f)) return(f)
  }
  stop("CSS file not found: ", p)
}

is_url = function(x) grepl('^(https?:)?//', x)

