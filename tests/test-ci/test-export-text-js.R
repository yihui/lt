# CSV/RTF text of a table built in headless Chromium (no Node.js) matches the
# Node.js build.

x = lt(data.frame(g.a = c('x{y}', 'é,z'), g.b = c(1.5, 22))) |>
  lt_header('Title') |> lt_spanner('G', c('g.a', 'g.b')) |> lt_note('A note')

assert("browser and Node builds of CSV and RTF text agree", {
  for (fmt in c('csv', 'rtf')) {
    node = lt_text(x, fmt, node = TRUE)
    browser = lt_text(x, fmt, node = FALSE)
    (browser %==% node)
  }
})

assert("CSV and RTF export plain text from HTML cells and retain footnotes", {
  x = lt(data.frame(
    group = c('<b>Drug A</b>', '<b>Drug B</b>'),
    n = c(95, 105), age = c(46.2, 47.9)
  )) |>
    lt_html('group') |>
    lt_label(n = I('Patients<br>N')) |>
    lt_footnote('Mean, in years', 'column', columns = 'age') |>
    lt_note('Simulated data')
  for (node in c(TRUE, FALSE)) {
    csv = lt_text(x, 'csv', node = node)
    (csv %==% c(
      'group,Patients N,age', 'Drug A,95,46.2', 'Drug B,105,47.9'
    ))
    rtf = paste(lt_text(x, 'rtf', node = node), collapse = '\n')
    (has_match(rtf, I('Patients\\line N')))
    (has_match(rtf, I('Drug A')))
    (has_match(rtf, I('Mean, in years')))
    (has_match(rtf, !I('<b>')))
  }
})

assert("lt_export(method = 'browser') writes the same CSV text as Node.js", {
  f = tempfile(fileext = '.csv')
  on.exit(unlink(f), add = TRUE)
  lt_export(x, f, method = 'browser')
  (xfun::read_utf8(f) %==% lt_text(x, 'csv', node = TRUE))
})
