#' lt: Lightweight tables via JSON specs and JavaScript
#'
#' A small grammar of tables. A table is a data frame plus a list of
#' operations (title, spanner, footnote, ...); the operations are serialized to
#' a JSON spec and applied to a plain semantic HTML table by a tiny vanilla
#' JavaScript runtime at render time.
#'
#' @name lt-package
#' @import stats
#' @keywords internal
'_PACKAGE'

#' Create a table specification
#'
#' Entry point of the lightweight grammar of tables. Returns an object (a
#' list) that records the data plus a list of table-modifying operations. The
#' object is rendered to HTML by [format()] (called automatically by the
#' print method).
#'
#' @param data A data frame (or anything coercible to one).
#' @param ... Arguments passed to methods.
#' @param wide For a time series (class `ts`), whether to lay a single monthly
#'   or quarterly series out with one row per year and one column per month or
#'   quarter. Otherwise, the table has a `Time` column and one column per
#'   series (`value` for a single series). The default is `TRUE` only for a
#'   single series with a frequency of 4 or 12.
#' @param auto_format Whether to automatically format numeric columns (rounding,
#'   thousand separators, percentage detection) and date/time columns (as
#'   `YYYY-MM-DD` or `YYYY-MM-DD HH:MM:SS`). Set to `FALSE` to disable
#'   for the whole table; use [lt_format()] on specific columns to disable
#'   selectively.
#' @param auto_label Whether to automatically clean column names for display
#'   by replacing separators (`.` and `_`) with spaces. Set to `FALSE` to
#'   show raw column names.
#' @param show_types Whether to tag each column with its type (e.g., `<dbl>`,
#'   `<chr>`, `<fct>`, `<date>`) under the column labels, like the types
#'   printed under a tibble's column names. In an interactive table (see
#'   [lt_interactive()]), the filter controls follow the tags.
#' @section HTML in cells:
#' By default all cell values and text (titles, labels, footnotes, ...) are
#' HTML-escaped, so special characters like `<`, `>`, and `&` render as
#' literal text. To emit content as raw HTML instead:
#'
#' - For body cells, mark whole columns with [lt_html()].
#' - For a title, subtitle, column label, spanner, footnote, or note, wrap the
#'   text in [I()]. For example, `lt_header(x, I("<b>Report</b>"))` renders the
#'   title as raw HTML, while `lt_header(x, "<b>Report</b>")` shows the literal
#'   `<b>` tags.
#' @section Interactivity:
#' When a cell value has been formatted (e.g., by auto-formatting or
#' [lt_format()]), the original value is stored in the cell's `title`
#' attribute and shown as a tooltip on hover. Additionally:
#'
#' - `Alt + Click` on a table toggles display of all raw values in that table.
#' - `Alt + Double-Click` on a table toggles raw values globally (all tables
#'   on the page).
#'
#' Raw values are shown as `(value)` after the formatted text, highlighted
#' with a light yellow background.
#' @section Missing values:
#' By default, missing (`NA`) cells display an em dash (`—`) so they are not
#' confused with empty strings. Change the table-wide default with the
#' `lt.missing` global option, e.g. `options(lt.missing = "n/a")`; set it to
#' the empty string (`options(lt.missing = "")`) to leave `NA` cells blank.
#' Use [lt_sub()] with `missing =` to override the text for specific columns.
#' @section Repeated data in `litedown::fuse()` documents:
#' A document often shows several tables built from the same data, e.g., one
#' data frame with different columns, groups, or formatting in each table.
#' To keep the output file small, `lt()` writes the data into the document only
#' once; the other tables just point to that copy instead of repeating the
#' data. This happens automatically when the document is rendered by
#' [litedown::fuse()], including documents that include child documents.
#'
#' Sharing saves space except for tiny data: a data frame with roughly 15 cells
#' or fewer (e.g., 5 rows by 3 columns) is about as small as the pointer to it,
#' so sharing it gains nothing and may add a few bytes. For anything larger, the
#' saving grows with the size of the data and the number of tables using it.
#' To share only data frames above a certain size, set the `lt.share_size`
#' global option (in bytes, as reported by [utils::object.size()]), e.g.,
#' `options(lt.share_size = 1e4)`; smaller data is then written into each
#' table. Use `options(lt.share_size = Inf)` to turn sharing off.
#' @return A table object that can be piped into `lt_*()` functions.
#' @export
#' @examples
#' d = data.frame(
#'   total_sales = c(1234567.891, 98765.4321),
#'   growth_pct = c(0.1234, 0.0567),
#'   start = as.Date(c("2024-01-15", "2024-06-30"))
#' )
#' # numbers, percentages, and column names are cleaned up for display
#' lt(d)
#' # raw column names and values
#' lt(d, auto_label = FALSE, auto_format = FALSE)
#' # a type tag under each column label
#' lt(d, show_types = TRUE)
#' # a monthly time series: one row per year, one column per month
#' lt(AirPassengers)
#' # a quarterly series, as a Time and value table; multiple series get a
#' # column each
#' q = ts(c(10.2, 11.5, 9.8, 12.1, 13.4, 12.9), start = c(2023, 1), frequency = 4)
#' lt(q, wide = FALSE)
#' lt(cbind(sales = q, cost = q * 0.6))
lt = function(data, ...) UseMethod('lt')

#' @rdname lt
#' @export
lt.default = function(
  data, auto_format = TRUE, auto_label = TRUE, show_types = FALSE, ...
) {
  grp = if (inherits(data, 'grouped_df'))
    setdiff(names(attr(data, 'groups')), '.rows')
  data = as.data.frame(
    data, stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE
  )
  x = structure(list(data = data, ops = list()), class = 'lt_tbl')
  if (!auto_format) x$auto_format = FALSE
  if (!auto_label) x$auto_label = FALSE
  # Dates ship as plain strings, so the browser must be told which columns they are
  if (length(dc <- names(data)[vapply(data, inherits, NA, 'Date')])) x$dates = I(dc)
  if (show_types) x$types = lapply(data, type_tag)
  if (length(grp)) x$row_group = I(grp)
  x
}

#' @rdname lt
#' @export
lt.ts = function(
  data, wide = NCOL(data) == 1 && frequency(data) %in% c(4, 12), ...
) {
  fr = frequency(data)
  tm = as.numeric(time(data))
  # a tiny offset guards against floating-point error in the year boundaries
  yr = floor(tm + 1e-6)
  cyc = as.integer(cycle(data))
  nms = if (fr == 12) month.abb else if (fr == 4) paste0('Q', 1:4) else seq_len(fr)
  d = if (wide && NCOL(data) == 1) {
    m = tapply(as.numeric(data), list(yr, cyc), identity)
    data.frame(Year = rownames(m), m, check.names = FALSE, row.names = NULL) |>
      setNames(c('Year', nms[as.integer(colnames(m))]))
  } else {
    d = if (NCOL(data) == 1) data.frame(value = as.numeric(data)) else
      as.data.frame(data, check.names = FALSE)
    # label times by year and period ("1949 Jan", "1991 #130") when they fall on
    # whole periods; otherwise by their value
    time = if (fr > 1 && isTRUE(all.equal(tm, yr + (cyc - 1) / fr)))
      paste(yr, if (fr %in% c(4, 12)) nms[cyc] else paste0('#', cyc)) else
      format(tm, trim = TRUE)
    cbind(Time = time, d)
  }
  lt.default(d, ...)
}

# A column's type as a short tag, in the style of tibble's printing
type_tag = function(x) {
  tag = if (is.factor(x)) 'fct' else if (inherits(x, 'Date')) 'date' else
    if (inherits(x, 'POSIXt')) 'time' else if (is.integer(x)) 'int' else
    if (is.double(x)) 'dbl' else if (is.character(x)) 'chr' else
    if (is.logical(x)) 'lgl' else if (is.list(x)) 'list' else abbreviate(class(x)[1])
  paste0('<', tag, '>')
}

drop_null = function(x) x[!vapply(x, is.null, logical(1))]

add_op = function(x, type, ...) {
  x$ops = c(x$ops, list(drop_null(list(type = type, ...))))
  x
}

`%||%` = function(x, y) if (is.null(x)) y else x

camel2dash = function(x) gsub('([A-Z])', '-\\L\\1', x, perl = TRUE)

# Canonicalize a `...`-style name = value mapping into a named list. Three
# forms give the same result:
#   f(a = 1, b = 2)               # named arguments
#   f(c(a = 1, b = 2))            # a single named vector or list
#   f(list(c("a", "b"), c(1, 2))) # a single list(names, values) of two parallel
#                                 #   vectors
# Any other `...` is returned unchanged for the caller's own unnamed-argument
# handling.
name_value_args = function(...) {
  args = list(...)
  if (length(args) != 1 || !is.null(names(args))) return(args)
  a = args[[1]]
  if (!is.null(names(a))) return(as.list(a))               # single named vector/list
  if (is.list(a) && length(a) == 2)                        # single list(names, values)
    return(set_names(a[[2]], a[[1]], to_list = TRUE))
  args
}

# Set names, optionally coercing x to list (as.list() would drop the class of
# x's values, e.g. I(), so lapply() instead)
set_names = function(x, nm, to_list = FALSE) {
  if (to_list) x = lapply(seq_along(x), function(i) x[i])
  names(x) = nm
  x
}

# Resolve a column selection to names. `cols` may be:
# - a one-sided formula; if its RHS references the pronoun `.` (the column
#   names), it is evaluated as a predicate: logical selects matching names,
#   character is used as-is, e.g. `~ endsWith(., '_time')` or
#   `~ grep('_x$', ., value = TRUE)`; otherwise the bare RHS variable names are
#   taken, e.g. `~ a + b`;
# - a character vector of column names;
# - integer positions (resolved against `names(data)` when `data` is supplied).
f_cols = function(cols, data = NULL) {
  if (inherits(cols, 'formula')) {
    rhs = cols[[length(cols)]]
    # predicate mode: `.` is bound to the column names
    if ('.' %in% all.vars(rhs)) {
      nms = names(data)
      val = eval(rhs, list(. = nms), environment(cols))
      return(if (is.logical(val)) nms[val] else val)
    }
    cols = all.vars(rhs)
  }
  if (is.numeric(cols) && !is.null(data)) cols = names(data)[cols]
  cols
}
