/* lt-export.js — table export formats (CSV, RTF) for lt.
 *
 * Plugin on the LT global (see lt.js), loaded after core. No DOM: each format
 * turns a plain model of the table into a string, so the same code serves the
 * download button of lt-interactive.js and Node (`lt_export()` in R). Add a
 * format by adding an entry to `formats`; the download menu lists them all.
 *
 *   LT.plugins.export.text(format, spec, rows?, src?)
 *
 * `spec` is a built spec (after LT.buildHtml), `rows` 1-based row indices
 * (default: all), `src` the cell text by column (default: displayed text).
 */
(root => {
  "use strict";
  const LT = root.LT;
  if (!LT?.plugins || LT.plugins.export) return;

  // Text fields are a plain string or, if wrapped in I() in R, a one-element
  // array of raw HTML (tags dropped).
  const plain = (v, br = "\n") => Array.isArray(v) ? String(v[0] ?? "")
    .replace(/<br\s*\/?>/gi, br).replace(/<[^>]*>/g, "") : String(v ?? "");

  // CSV: quote (doubling quotes) only if comma, quote, or newline.
  const csvField = v => /[",\n]/.test(v) ? '"' + v.replace(/"/g, '""') + '"' : v;
  const csv = m => [m.head.map(h => h.replace(/\n/g, " ")), ...m.rows]
    .map(r => r.map(csvField).join(",")).join("\n");

  // RTF: escape \ { }, line breaks, and non-ASCII (as signed 16-bit \u codes).
  const escapeRtf = v => v.replace(/[\\{}]/g, "\\$&").replace(/\r?\n/g, "\\line ")
    .replace(/[^\x00-\x7f]/g, c => `\\u${(c.charCodeAt(0) << 16) >> 16}?`);
  const rtfEsc = v => {
    if (!Array.isArray(v)) return escapeRtf(v);
    const tags = { b: "b", strong: "b", i: "i", em: "i", u: "ul" },
          stack = [], out = [];
    for (const token of String(v[0] ?? "").match(/<[^>]*>|[^<]+|</g) || []) {
      if (!token.startsWith("<") || token === "<") {
        out.push(escapeRtf(token));
        continue;
      }
      const m = token.match(/^<\s*(\/?)\s*([a-z][\w-]*)\b[^>]*>$/i);
      if (!m) continue;
      const tag = m[2].toLowerCase();
      if (tag === "br" && !m[1]) out.push("\\line ");
      else if (Object.hasOwn(tags, tag)) {
        if (!m[1] && !/\/\s*>$/.test(token)) {
          stack.push(tag);
          out.push(`{\\${tags[tag]} `);
        } else if (m[1]) {
          const i = stack.lastIndexOf(tag);
          if (i >= 0) while (stack.length > i) { stack.pop(); out.push("}"); }
        }
      }
    }
    while (stack.length) { stack.pop(); out.push("}"); }
    return out.join("");
  };
  // A fixed look: rules above and below the header and below the last row, bold
  // header, spanners as merged cells, title above and notes below, column
  // widths by text length.
  const rtf = ({ head, rows, align, indent, groups, spans, title, subtitle, footnotes, notes, marks }) => {
    const W = 9360,  // text width in twips (6.5in)
          len = head.map((h, j) => Math.min(30, rows.reduce((n, r) => Math.max(n, plain(r[j]).length), Math.max(4, plain(h).length)))),
          tot = len.reduce((a, b) => a + b, 0),
          sup = n => n?.length ? `{\\super ${n.join(",")}}` : "";
    let x = 0;
    const edge = len.map(l => x += Math.round(l / tot * W)),
          // cells: [text, {a: align, b: bold, li: indent, bd: border sides, m: merge}]
          row = cells => "\\trowd\\trgaph60" + cells.map(([, o], j) =>
            (o.m || "") + [...(o.bd || "")].map(s => `\\clbrdr${s}\\brdrs\\brdrw10`).join("") + `\\cellx${edge[j]}`
          ).join("") + cells.map(([t, o]) =>
            `\\pard\\intbl\\q${o.a || "l"}${o.li ? `\\li${o.li}` : ""} ${o.b ? `{\\b ${rtfEsc(t)}}` : rtfEsc(t)}${sup(o.fn)}\\cell`
          ).join("") + "\\row\n",
          out = ["{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}\\fs18\n"];
    if (plain(title)) out.push(`{\\pard\\qc\\b ${rtfEsc(title)}${sup(marks.title)}\\par}\n`);
    if (plain(subtitle)) out.push(`{\\pard\\qc ${rtfEsc(subtitle)}${sup(marks.subtitle)}\\par}\n`);
    if (spans.length) {
      const cells = [];
      for (let j = 0; j < head.length;) {
        const s = spans.find(s => s.from === j);
        if (!s) { cells.push(["", { bd: "t" }]); j++; continue; }
        cells.push([s.label, { a: "c", bd: "tb", m: "\\clmgf", fn: s.fn }]);
        for (let k = 1; k < s.n; k++) cells.push(["", { bd: "tb", m: "\\clmrg" }]);
        j += s.n;
      }
      out.push(row(cells));
    }
    out.push(row(head.map((h, j) => [h, {
      a: align[j], b: 1, bd: (spans.length ? "" : "t") + "b", fn: marks.head[j]
    }])));
    let prev = [];
    rows.forEach((r, i) => {
      // a bold row spanning the table whenever a row group starts
      const g = groups[i], k = g.findIndex((l, d) => plain(l) !== plain(prev[d]));
      if (k >= 0) g.slice(k).forEach((l, d) => l && out.push(row(head.map((_, j) =>
        j ? ["", { m: "\\clmrg" }] : [l, {
          b: 1, li: (k + d) * 240, m: "\\clmgf", fn: marks.groups[i]?.[k + d]
        }]))));
      prev = g;
      out.push(row(r.map((t, j) => [t, {
        a: align[j], li: j ? 0 : indent[i] * 240, bd: i === rows.length - 1 ? "b" : "",
        fn: marks.rows[i]?.[j]
      }])));
    });
    footnotes.forEach((n, i) => out.push(`{\\pard\\fs16 ${sup([i + 1])} ${rtfEsc(n)}\\par}\n`));
    for (const n of notes) out.push(`{\\pard\\fs16 ${rtfEsc(n)}\\par}\n`);
    return out.join("") + "}";
  };

  // Registered formats: key (also the file extension) -> label, MIME type, and
  // `fn(model)`.
  const formats = {
    csv: { label: "CSV", mime: "text/csv", fn: csv },
    rtf: { label: "RTF", mime: "application/rtf", fn: rtf },
  };

  // Row group labels (outermost first) of each row: from the hidden group
  // columns (rowspan mode) or the separator groups.
  const groupsOf = (spec, rows, src, text, raw) => {
    const span = spec._rowspan, sep = {};
    for (const g of spec._groups || [])
      for (const r of g.rows) sep[r] = text(g.raw ? [g.label] : g.label);
    return rows.map(r => span ? span.map(c => {
      const v = src[c]?.[r - 1] ?? "";
      return text(raw(c) ? [v] : v);
    }) : sep[r] ? [sep[r]] : []);
  };

  // The table as plain strings: header, body rows, and what a format may use
  // beyond them (alignment, row indents, row groups, spanners as column
  // ranges, title, notes).
  const model = (spec, rows, src = spec._display, rich = false) => {
    const cols = spec._cols, t = spec._tbl, ind = spec._indent,
          raw = c => spec.html_cols === true ||
            (Array.isArray(spec.html_cols) && spec.html_cols.includes(c)),
          text = v => rich && Array.isArray(v) ? v : plain(v),
          fns = rich ? spec.footnotes || [] : [],
          reg = LT.indexFootnotes(fns), match = LT.matcher(fns, reg.idx);
    rows ||= Array.from({ length: src[cols[0]]?.length ?? 0 }, (_, i) => i + 1);
    const groups = groupsOf(spec, rows, src, text, raw);
    const groupKeys = fns.length ? groupsOf(spec, rows, spec.data || {}, v =>
            Array.isArray(v) ? String(v[0] ?? "") : String(v ?? ""), () => false) : [],
          bodyMark = (r, c) => [...new Set(fns.filter(f => {
            const loc = f.location;
            return loc.type === "body" && loc.columns?.includes(c) &&
              (!loc.rows || loc.rows.includes(r));
          }).map(f => reg.idx[f.text]))].sort((a, b) => a - b);
    return {
      head: t.labels.map(text),
      rows: rows.map(r => cols.map(c => {
        const v = src[c]?.[r - 1] ?? "";
        return text(raw(c) ? [v] : v);
      })),
      align: t.align.map(a => ({ center: "c", right: "r" })[a] || "l"),
      indent: rows.map(r => ind?.[r - 1] || 0),
      groups,
      spans: (t.spanners || []).map(s => ({
        label: text(s.label), from: cols.indexOf(s.columns[0]), n: s.columns.length,
        fn: match("column_spanners", String(s.label))
      })),
      title: text(t.header.title), subtitle: text(t.header.subtitle),
      footnotes: reg.order.map(text),
      notes: (t.notes || []).map(text),
      marks: rich && {
        title: match("title", "title"), subtitle: match("title", "subtitle"),
        head: cols.map(c => match("column_labels", c)),
        groups: groupKeys.map(g => g.map(v => match("row_groups", v))),
        rows: fns.length ? rows.map(r => cols.map(c => bodyMark(r, c))) : []
      }
    };
  };

  LT.plugins.export = {
    formats, model,
    text: (fmt, spec, rows, src) => formats[fmt].fn(model(spec, rows, src, fmt === "rtf"))
  };
})(window);
