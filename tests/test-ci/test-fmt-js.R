# Number and date formatting: fmt_number (decimals, significant digits,
# percent, big_mark, minus sign, prefix/suffix, infinity), auto-format, fmt_date.

assert("fmt_number formats decimals", {
  html = build(list(
    data = list(x = c(1.1, 2.346)),
    ops = list(list(type = "fmt_number", columns = list("x"), decimals = 2))
  ))
  (has_match(html, ">1\\.10</td>.*>2\\.35</td>"))
})

assert("fmt_number formats significant digits across magnitudes", {
  # 3 sig figs across magnitudes: small values gain decimals, large lose them
  html = build(list(
    data = list(x = c(0.0042857, 4285.7)),
    ops = list(list(type = "fmt_number", columns = list("x"), sig_digits = 3))
  ))
  (has_match(html, ">0\\.00429</td>.*>4290</td>"))
  # toPrecision gives "4.29e+3"; expand to plain decimal, big_mark still applies
  html = build(list(
    data = list(x = 4285.7),
    ops = list(list(type = "fmt_number", columns = list("x"),
                    sig_digits = 2, big_mark = ","))
  ))
  (has_match(html, ">4,300</td>"))
  # typographic minus (U+2212)
  html = build(list(
    data = list(x = -0.0042857),
    ops = list(list(type = "fmt_number", columns = list("x"), sig_digits = 2))
  ))
  (has_match(html, I(">−0.0043</td>")))
})

assert("auto-format picks decimals from value width", {
  # Values <1 get up to 4 decimals; big_mark is a non-breaking space (U+00A0)
  html = build(list(data = list(x = c(0.123456, 0.987))))
  (has_match(html, ">0\\.1235</td>.*>0\\.9870</td>"))
  # Large values are rounded to 0 decimals and grouped.
  html = build(list(data = list(x = c(1234.5, 9999.9))))
  (has_match(html, ">1 235</td>.*>10 000</td>"))
})

assert("auto_format = FALSE leaves numbers untouched", {
  html = build(list(data = list(x = c(1.23456, 2.34567)), auto_format = FALSE))
  (has_match(html, ">1\\.23456</td>.*>2\\.34567</td>"))
})

assert("fmt_number percent without decimals has no floating-point noise", {
  html = build(list(
    data = list(x = c(0.56, 0.07)),
    ops = list(list(type = "fmt_number", columns = list("x"), percent = TRUE))
  ))
  (has_match(html, I(">56%</td>")))
  (has_match(html, I(">7%</td>")))
})

assert("fmt_number with percent, big_mark, and minus sign", {
  html = build(list(
    data = list(x = c(0.1234, 12345.678)),
    ops = list(list(type = "fmt_number", columns = list("x"),
                    percent = TRUE, decimals = 1, big_mark = ","))
  ))
  (has_match(html, ">12\\.3%</td>.*>1,234,567\\.8%</td>"))
  # real minus (U+2212), not hyphen
  html = build(list(
    data = list(n = -1234567),
    ops = list(list(type = "fmt_number", columns = list("n"), big_mark = ","))
  ))
  (has_match(html, ">−1,234,567</td>"))
})

assert("infinity renders as ∞, with minus sign depending on formatting", {
  # raw infinities in a non-numeric column use ASCII hyphen
  html = build(list(data = list(x = c(Inf, -Inf)), auto_format = FALSE))
  (has_match(html, ">∞</td>.*>-∞</td>"))
  # auto-formatted numeric column: typographic minus
  html = build(list(data = list(x = c(1.5, Inf, -Inf))))
  (has_match(html, ">∞</td>.*>−∞</td>"))
  # explicit fmt_number keeps ±∞, typographic minus
  html = build(list(
    data = list(x = c(Inf, -Inf)),
    ops = list(list(type = "fmt_number", columns = list("x"), decimals = 2))
  ))
  (has_match(html, ">∞</td>.*>−∞</td>"))
})

assert("fmt_number prefix and suffix", {
  html = build(list(
    data = list(price = c(1234.5, 678.9)),
    ops = list(list(
      type = "fmt_number", columns = list("price"),
      decimals = 2, big_mark = ",", prefix = "$"
    ))
  ))
  (has_match(html, '>\\$1,234\\.50</td>.*>\\$678\\.90</td>'))
  # suffix
  html = build(list(
    data = list(weight = c(75, 80)),
    ops = list(list(
      type = "fmt_number", columns = list("weight"), suffix = " kg"
    ))
  ))
  (has_match(html, '>75 kg</td>.*>80 kg</td>'))
  # prefix + percent
  html = build(list(
    data = list(rate = c(0.05, 0.12)),
    ops = list(list(
      type = "fmt_number", columns = list("rate"),
      decimals = 1, percent = TRUE, prefix = "+"
    ))
  ))
  (has_match(html, '>\\+5\\.0%</td>.*>\\+12\\.0%</td>'))
})

assert("fmt_number supports conditional display transforms", {
  html = build(list(
    data = list(amount = c(1234.5, -1234.5, 0)),
    ops = list(list(
      type = "fmt_number", columns = list("amount"),
      decimals = 2, big_mark = ",",
      transform = "(v, s) => v < 0 ? '(' + s.replace(/^−/, '') + ')' : s"
    ))
  ))
  (has_match(html, '>1,234\\.50</td>.*>\\(1,234\\.50\\)</td>.*>0\\.00</td>'))
})

assert("fmt_date formats ISO date strings", {
  # dates are local midnight in JS; build expected UTC strings in R, same TZ
  utc = function(x, fmt) format(as.POSIXct(paste(x, '00:00'), tz = ''), fmt, tz = 'UTC')
  iso = utc('2024-01-15', '%Y-%m-%dT%H:%M:%OS3Z')
  html = build(list(
    data = list(event = c("A", "B"), date = c("2024-01-15", "2024-06-30")),
    ops = list(list(type = "fmt_date", columns = list("date"), method = "toISOString"))
  ))
  (has_match(html, paste0('>', iso, '</td>.*>', utc('2024-06-30', '%Y-%m-%dT%H:%M:%OS3Z'), '</td>')))
  # toUTCString
  html = build(list(
    data = list(date = "2024-01-15"),
    ops = list(list(type = "fmt_date", columns = list("date"), method = "toUTCString"))
  ))
  (has_match(html, paste0('>', utc('2024-01-15', '%a, %d %b %Y %H:%M:%S GMT'), '</td>')))
  # fmt_date skips nulls; em dash comes from the missing default injected on
  # the render path (see with_missing())
  html = build(list(
    data = list(date = list("2024-01-15", NULL)),
    ops = list(list(type = "fmt_date", columns = list("date"), method = "toISOString"))
  ))
  (has_match(html, paste0('>', iso, '</td>.*>—</td>')))
})
