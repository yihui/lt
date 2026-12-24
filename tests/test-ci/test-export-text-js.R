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

assert("RTF preserves basic inline HTML formatting without changing CSV", {
  x = lt(data.frame(
    html = '<strong>bold <em>é {x}</em></strong><br><u>under</u>',
    literal = '<b>literal</b>'
  )) |>
    lt_html(~ html) |>
    lt_label(html = I('A <i>label</i>')) |>
    lt_footnote(I('An <em>explanation</em>'), 'column', ~ html) |>
    lt_note(I('A <b>note</b>'))
  (lti_eval(x, 't.querySelector("tbody strong em").textContent') %==% 'é {x}')
  for (node in c(TRUE, FALSE)) {
    csv = lt_text(x, 'csv', node = node)
    (csv %==% c(
      'A label,literal', '"bold é {x}',
      'under",<b>literal</b>'
    ))
    rtf = paste(lt_text(x, 'rtf', node = node), collapse = '\n')
    (has_match(rtf, I('{\\b bold {\\i \\u233? \\{x\\}}}')))
    (has_match(rtf, I('\\line {\\ul under}')))
    (has_match(rtf, I('A {\\i label}')))
    (has_match(rtf, I('An {\\i explanation}')))
    (has_match(rtf, I('A {\\b note}')))
    (has_match(rtf, I('<b>literal</b>')))
  }
})

assert("RTF keeps formatted row groups without repeating them", {
  d = data.frame(group = c('<b>A</b>', '<b>A</b>', '<i>B</i>'), n = 1:3)
  for (sep in c(FALSE, TRUE)) {
    x = lt(d) |> lt_html(~ group) |> lt_group(~ group, sep = sep)
    for (node in c(TRUE, FALSE)) {
      rtf = paste(lt_text(x, 'rtf', node = node), collapse = '\n')
      (count_str(rtf, '{\\b A}') %==% 1L)
      (count_str(rtf, '{\\i B}') %==% 1L)
    }
  }
})

assert("lt_export(method = 'browser') writes the same CSV text as Node.js", {
  f = tempfile(fileext = '.csv')
  on.exit(unlink(f), add = TRUE)
  lt_export(x, f, method = 'browser')
  (xfun::read_utf8(f) %==% lt_text(x, 'csv', node = TRUE))
})
