# Footnotes: tfoot rendering and markers on title, column labels, and row
# groups (starts_with and rowspan modes).

assert("footnotes render in tfoot", {
  html = build(list(
    data = list(x = 1),
    footnotes = list(list(
      text = "A note",
      location = list(type = "column_labels", columns = list("x"))
    ))
  ))
  (has_match(html, '<tfoot class="lt-footer">.*> A note</td>'))
})

assert("footnote on the title renders a marker in the caption", {
  html = build(list(
    data = list(x = 1),
    header = list(title = "T"),
    footnotes = list(list(
      text = "tn", location = list(type = "title", group = "title")
    ))
  ))
  (has_match(html, 'class="lt-title".*class="lt-fnref".*> tn</td>'))
})

assert("footnote on an I()-wrapped spanner renders its marker", {
  x = lt(data.frame(group = "A", a = 1, b = 2)) |>
    lt_spanner(I("<strong>Treatment</strong>"), ~ a + b) |>
    lt_footnote("Randomized 1:1", "spanner",
      columns = "<strong>Treatment</strong>")
  html = as.character(lt_static(
    x, method = 'node', css = FALSE, fragment = TRUE
  ))
  (has_match(html, I(
    '<strong>Treatment</strong><sup class="lt-fnref">1</sup>'
  )))
  (has_match(html, I('> Randomized 1:1</td>')))
  (lti_eval(
    x, 't.querySelector(".lt-spanner .lt-fnref")?.textContent ?? ""'
  ) %==% '1')
})

assert("footnote on row groups matches by starts_with", {
  html = build(list(
    data = list(g = c("Apple", "Banana"), v = c(1, 2)),
    row_group = "g",
    footnotes = list(list(
      text = "sn",
      location = list(type = "row_groups", match = "starts_with", value = "App")
    ))
  ))
  # Marker attaches to the "Apple" group header, and only one footnote exists.
  (has_match(html, 'Apple<sup class="lt-fnref".*> sn</td>'))
  (has_match(html, !"Banana<sup"))
})

assert("footnote on row groups renders in rowspan mode", {
  # array row_group uses rowspan mode; marker must still attach to the label cell
  html = build(list(
    data = list(g = c("A", "A", "B"), v = c(1, 2, 3)),
    row_group = list("g"),
    footnotes = list(list(
      text = "fn",
      location = list(type = "row_groups", match = "exact", values = list("A"))
    ))
  ))
  # Marker on the "A" label cell; "B" has no marker; one footnote in tfoot.
  (has_match(html, 'class="lt-row-group lt-row-open">A<sup class="lt-fnref"'))
  (has_match(html, !">B<sup"))
})

assert("several footnotes at one location all show, numbered together", {
  loc = function(...) list(type = "column_labels", columns = list("x"))
  html = build(list(
    data = list(x = 1, y = 2),
    footnotes = list(
      list(text = "one", location = loc()), list(text = "two", location = loc()),
      list(text = "three", location = list(type = "body", columns = list("y"), rows = list(1L))),
      list(text = "one", location = list(type = "body", columns = list("y"), rows = list(1L)))
    )
  ))
  (has_match(html, '>x<sup class="lt-fnref">1,2</sup>'))
  (has_match(html, '<td[^>]*>2<sup class="lt-fnref">1,3</sup>'))
  (has_match(html, '> two</td>'))
})
