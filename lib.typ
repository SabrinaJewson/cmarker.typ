#let _p = plugin("./plugin.wasm")
#let render-with-metadata(
  markdown,
  smart-punctuation: true,
  math: none,
  task-list-marker: none,
  h1-level: 1,
  set-document-title: true,
  raw-typst: true,
  html: (:),
  label-prefix: "",
  prefix-label-uses: true,
  heading-labels: "github",
  scope: (:),
  show-source: false,
  blockquote: none,
  metadata-block: none,
) = {
  // A simple system for tagging content with invisible metadata.
  // Used to implement various HTML tags that need some amount of structure.
  let tag-content(content, tag, data: none) = [#metadata((tag, data))#content]
  let is-tagged(content, tag) = (
    content.func() == [].func()
      and content.children.len() == 2
      and content.children.at(0).func() == metadata
      and content.children.at(0).value.len() == 2
      and content.children.at(0).value.at(0) == tag
  )
  let untag-content(content) = (..content.children.at(0).value, content.children.at(1))
  let take-tagged-children(content, tag) = {
    if type(tag) != array {
      tag = (tag,)
    }
    let tagged = ()
    let rest = ()
    if tag.any(t => is-tagged(content, t)) {
      tagged.push(untag-content(content))
    } else if content.func() == [].func() {
      for child in content.children {
        if tag.any(t => is-tagged(child, t)) {
          tagged.push(untag-content(child))
        } else {
          rest.push(child)
        }
      }
    } else {
      rest.push(content)
    }
    (tagged: tagged, rest: for r in rest { r })
  }
  let untag-children(content, tag) = take-tagged-children(content, tag).tagged

  if type(markdown) == content and markdown.has("text") {
    markdown = markdown.text
  }
  assert(type(markdown) == str, message: "Markdown must be a string")

  // Backward compatibility
  if blockquote != none {
    assert(type(blockquote) == function, message: "blockquote must be a function")
    scope += (
      quote: (block: false, ..rest) => if block { blockquote(..rest) } else { quote(..rest) },
    )
  }
  // Backward compatibility
  if "rule" in scope {
    scope += (divider: scope.rule)
  }

  let labelify(content, attrs) = {
    if attrs.at("id", default: "") != "" {
      [#content#label(label-prefix + attrs.id)]
    } else {
      content
    }
  }

  assert(type(label-prefix) == str, message: "label-prefix must be a string")
  let label-use-prefix = if prefix-label-uses { label-prefix } else { "" }

  let heading-fn(level) = (attrs, body) => {
    let level = h1-level + level
    if level < 0 {
      body
    } else if level == 0 {
      if set-document-title {
        set document(title: body)
        title()
      } else {
        title(body)
      }
    } else {
      scope.at("heading", default: heading)(level: level, body)
    }
  }

  // https://github.com/typst/typst/issues/2196#issuecomment-1728135476
  let to-string(it) = {
    if type(it) == str {
      it
    } else if type(it) != content {
      str(it)
    } else if it.has("text") {
      it.text
    } else if it.has("children") {
      it.children.map(to-string).join()
    } else if it.has("body") {
      to-string(it.body)
    } else if it == [ ] {
      " "
    }
  }

  // <li>, <dt>, <dd>, <figcaption> and the table parts are tagged for their parents to collect,
  // so they cannot be decorated. Of these, all but <tr>, <thead> and <tfoot> label their body
  // instead; those three have nothing to carry a label, as Typst tables have no row element.
  let tagged-tags = (
    "li",
    "dt",
    "dd",
    "figcaption",
    "tr",
    "thead",
    "tfoot",
    "th",
    "td",
  )
  // The block-level elements that support the `align` attribute. It is obsolete, but still common;
  // see HTML 4.01 section 15.1.2 (https://www.w3.org/TR/html401/present/graphics.html), where it applies
  // to <p>, <div>, <h1>–<h6>, <table> and the table parts, and the "Non-conforming features"
  // section of the HTML spec (https://html.spec.whatwg.org/#non-conforming-features).
  // Inline elements never get it, as wrapping them in `align` would force a block.
  // <hr> and <img> are left out: for <hr> it has no effect on a full-width divider,
  // and for <img> it is about floating, not centring. <th> and <td> handle it themselves,
  // and <tr>, <thead> and <tfoot> do not as Typst has no element to align a whole row with.
  let align-tags = ("p", "div", "h1", "h2", "h3", "h4", "h5", "h6", "table")
  let is-centered(attrs) = lower(attrs.at("align", default: "")) == "center"

  // Gives every default element an `id` (as a label) and `align="center"`.
  let decorate(tag, value) = {
    if tag in tagged-tags {
      return value
    }
    let (kind, callback) = if type(value) == function { ("normal", value) } else { value }
    let finish(attrs, content) = {
      let content = labelify(content, attrs)
      if tag in align-tags and is-centered(attrs) {
        scope.at("align", default: align)(center, content)
      } else {
        content
      }
    }
    let decorated = if kind == "void" {
      attrs => finish(attrs, callback(attrs))
    } else {
      (attrs, body) => finish(attrs, callback(attrs, body))
    }
    (kind, decorated)
  }

  // The HTML block-level elements, as listed under "flow content" and "sectioning content" of the
  // HTML spec, that do not already map to a block-level Typst element. (<h1>–<h6>, <ul>, <ol>,
  // <dl>, <hr>, <table>, <blockquote>, <figure> and <pre> do, <center> does as well, and <li>, <dt>,
  // <dd>, <figcaption> and the table parts are handled by their parents.)
  // <summary> is block-level as well, but is defined separately as it is also bold.
  // <menu> is left out because it is a list, and <dialog> because it is hidden by default.
  // Like in a browser, they start a new paragraph before and after their body.
  let block-level-tags = (
    "address",
    "article",
    "aside",
    "details",
    "div",
    "fieldset",
    "footer",
    "form",
    "header",
    "hgroup",
    "legend",
    "main",
    "nav",
    "p",
    "search",
    "section",
  )
  let block-level(attrs, body) = [#parbreak()#body#parbreak()]

  let default-html = (
    sub: (attrs, body) => scope.at("sub", default: sub)(body),
    sup: (attrs, body) => scope.at("sup", default: super)(body),
    mark: (attrs, body) => scope.at("highlight", default: highlight)(body),
    h1: heading-fn(0),
    h2: heading-fn(1),
    h3: heading-fn(2),
    h4: heading-fn(3),
    h5: heading-fn(4),
    h6: heading-fn(5),

    li: (attrs, body) => tag-content(labelify(body, attrs), "<li>"),
    ul: (attrs, body) => {
      scope.at("list", default: list)(..untag-children(body, "<li>").map(((_, _, c)) => c))
    },
    ol: (attrs, body) => {
      scope.at("enum", default: enum)(..untag-children(body, "<li>").map(((_, _, c)) => c))
    },

    dt: (attrs, body) => tag-content(labelify(body, attrs), "<dt>"),
    dd: (attrs, body) => tag-content(labelify(body, attrs), "<dd>"),
    dl: (attrs, body) => scope.at("terms", default: terms)(..(
      untag-children(body, ("<dt>", "<dd>"))
        .map(((_, _, c)) => c)
        .chunks(2, exact: true)
        .map(((t, d)) => terms.item(t, d))
    )),

    tr: (attrs, body) => tag-content(body, "<tr>"),
    thead: (attrs, body) => tag-content(body, "<thead>"),
    tfoot: (attrs, body) => tag-content(body, "<tfoot>"),
    th: (attrs, body) => tag-content(labelify(body, attrs), "<td>", data: attrs),
    td: (attrs, body) => tag-content(labelify(body, attrs), "<td>", data: attrs),
    table: (attrs, body) => {
      let rows = (header: (), body: (), footer: ())
      for (tag, _, child) in untag-children(body, ("<tr>", "<thead>", "<tfoot>")) {
        if tag == "<thead>" {
          for (_, _, row) in untag-children(child, "<tr>") {
            rows.header.push(untag-children(row, "<td>"))
          }
        } else if tag == "<tfoot>" {
          for (_, _, row) in untag-children(child, "<tr>") {
            rows.footer.push(untag-children(row, "<td>"))
          }
        } else if tag == "<tr>" {
          rows.body.push(untag-children(child, "<td>"))
        }
      }
      if rows.header.len() == 0 and rows.body.len() == 0 and rows.footer.len() == 0 {
        return table()
      }
      // FIXME: This is likely buggy for exotic uses of rowspan and colspan.
      let columns = calc.max(
        ..rows.header.map(r => r.len()),
        ..rows.body.map(r => r.len()),
        ..rows.footer.map(r => r.len()),
      )
      let start-i = 0
      for (k, section) in rows {
        rows.insert(k, section.enumerate().map(((i, row)) => {
          row = row.map(((_, attrs, td)) => {
            let rowspan = int(attrs.at("rowspan", default: "1"))
            let colspan = int(attrs.at("colspan", default: "1"))
            let cell-align = if is-centered(attrs) { center } else { auto }
            table.cell(rowspan: rowspan, colspan: colspan, align: cell-align, y: start-i + i, td)
          })
          row
        }))
        start-i += section.len()
      }
      let args = ()
      if rows.header.len() != 0 {
        args.push(table.header(..rows.header.flatten()))
      }
      args += rows.body.flatten()
      if rows.footer.len() != 0 {
        args.push(table.footer(..rows.footer.flatten()))
      }
      scope.at("table", default: table)(columns: columns, ..args)
    },

    figcaption: (attrs, body) => tag-content(labelify(body, attrs), "<figcaption>"),
    figure: (attrs, body) => {
      let (tagged: captions, rest) = take-tagged-children(body, "<figcaption>")
      let caption = if captions.len() >= 1 { captions.at(0).at(2) } else { none }
      figure(caption: caption, rest)
    },

    hr: ("void", (attrs) => (scope.at("divider", default: divider))()),
    a: (attrs, body) => scope.at("link", default: link)(
      if attrs.href.starts-with("#") {
        label(label-use-prefix + attrs.href.slice(1))
      } else {
        attrs.href
      },
      body,
    ),
    em: (attrs, body) => scope.at("emph", default: emph)(body),
    strong: (attrs, body) => scope.at("strong", default: strong)(body),
    s: (attrs, body) => scope.at("strike", default: strike)(body),
    b: (attrs, body) => scope.at("strong", default: strong)(body),
    i: (attrs, body) => scope.at("emph", default: emph)(body),
    u: (attrs, body) => scope.at("underline", default: underline)(body),
    ins: (attrs, body) => scope.at("underline", default: underline)(body),
    del: (attrs, body) => scope.at("strike", default: strike)(body),
    small: (attrs, body) => scope.at("text", default: text)(size: 0.8em, body),
    q: (attrs, body) => scope.at("quote", default: quote)(block: false, body),
    // Although we stringify the body, <code> cannot be a raw text element because raw text elements
    // - have their content ignored by heading ID generation and
    // - include nested HTML in the string,
    // both of which are undesirable for <code>.
    // The same applies to <kbd>, <samp> and <pre>.
    code: (attrs, body) => scope.at("raw", default: raw)(to-string(body)),
    kbd: (attrs, body) => scope.at("raw", default: raw)(to-string(body)),
    samp: (attrs, body) => scope.at("raw", default: raw)(to-string(body)),
    // Because the nested <code> is stringified too, <pre><code>…</code></pre> is a single raw block.
    pre: (attrs, body) => scope.at("raw", default: raw)(block: true, to-string(body)),
    // <center> is deprecated HTML, but is still common in READMEs and other existing Markdown.
    center: (attrs, body) => scope.at("align", default: align)(center, body),
    br: ("void", (attrs) => scope.at("linebreak", default: linebreak)()),
    img: ("void", (attrs) => {
      let args = (:)

      let parse-dim(dim) = {
        if dim.ends-with("%") {
          int(dim.slice(0, -1)) * 1%
        } else {
          // When exporting as PDF, the inherent size of the image is converted into `pt` for its
          // default size. HTML uses `px` instead, meaning this gives wrong results:
          // https://github.com/typst/typst/issues/8136
          int(dim) * 1pt
        }
      }

      let width = attrs.at("width", default: none)
      if width != none {
        args += (width: parse-dim(width))
      }
      let height = attrs.at("height", default: none)
      if height != none {
        args += (height: parse-dim(height))
      }

      scope.at("image", default: image)(attrs.src, alt: attrs.at("alt", default: none), ..args)
    }),
    blockquote: (attrs, body) => scope.at("quote", default: quote)(block: true, body),

    svg: ("raw-text", (attrs, body) => {
      let escape(s) = {
        for c in s {
          if c == "\"" {
            "&quot;"
          } else if c == "&" {
            "&amp;"
          } else {
            c
          }
        }
      }

      let attrs = attrs.pairs().map(((k, v)) => k + "=\"" + escape(v) + "\"").join(" ")
      let svg = "<svg " + attrs + ">" + body + "</svg>"
      scope.at("image", default: image)(bytes(svg), format: "svg")
    }),

    summary: (attrs, body) => block-level(attrs, scope.at("strong", default: strong)(body)),
    ..block-level-tags.map(tag => (tag, block-level)).to-dict(),

  )

  html = default-html.pairs().map(((tag, value)) => (tag, decorate(tag, value))).to-dict() + html

  let flags = 0
  if smart-punctuation {
    flags += 0b00000001
  }
  if raw-typst {
    flags += 0b00000010
  }
  if math != none {
    assert(type(math) == function, message: "math must be a function")
    flags += 0b00000100
    scope += (math: math)
  }
  if set-document-title {
    flags += 0b00001000
  }
  if task-list-marker != none {
    assert(type(task-list-marker) == function, message: "task-list-marker must be a function")
    flags += 0b00010000

    // We use manual counters even for `enum`s, even though they could use numberings. This is
    // because in certain edge cases, numberings are not unique: a reversed list may have several
    // items numbered at zero.
    let list-counter = counter("cmarker-list")
    let enum-counter = counter("cmarker-enum")

    scope += (
      list-helper: data => depth => {
        list-counter.step(level: depth + 1)
        context {
          let i = list-counter.get().last()
          let v = data.at(i - 1)
          if v > 0 {
            task-list-marker(v == 2)
          } else if type(list.marker) == content {
            list.marker
          } else if type(list.marker) == array {
            list.marker.at(calc.rem(depth, list.marker.len()))
          } else {
            (list.marker)(depth)
          }
        }
        list-counter.update((..c, i) => if i < data.len() { (..c.pos(), i) } else { c.pos() })
      },
      enum-helper: data => (..numbers) => {
        enum-counter.step(level: numbers.len())
        context {
          let i = enum-counter.get().last()
          let v = data.at(i - 1)
          if v > 0 {
            task-list-marker(v == 2)
          } else if enum.full {
            numbering(enum.numbering, ..numbers)
          } else {
            numbering(enum.numbering, numbers.pos().last())
          }
        }
        enum-counter.update((..c, i) => if i < data.len() { (..c.pos(), i) } else { c.pos() })
      },
    )
  }

  let heading-labels = {
    if heading-labels == none { 0 }
    else if heading-labels == "github" { 1 }
    else if heading-labels == "jupyter" { 2 }
    else { assert(false, message: "invalid heading-labels") }
  }

  assert(type(h1-level) == int, message: "h1-level must be an integer")
  assert(-128 <= h1-level and h1-level <= 127, message: "h1-level must be in the range [-128, 127]")
  // Reinterpret 8-bit 2’s complement (i8) as a u8
  h1-level = if h1-level < 0 { 256 + h1-level } else { h1-level }

  let options-bytes = (flags, h1-level, heading-labels)

  options-bytes += array(bytes(label-prefix)) + (0xFF,)
  options-bytes += array(bytes(label-use-prefix)) + (0xFF,)

  scope.html = (:)
  for (tag-name, value) in html {
    let (kind, callback) = if type(value) == function { ("normal", value) } else { value }
    assert(type(callback) == function, message: "HTML callback must be a function")
    scope.html.insert(tag-name, callback)
    options-bytes += array(bytes(tag-name))
    options-bytes.push(if kind == "void" {
      0xFC
    } else if kind == "raw-text" {
      0xFD
    } else if kind == "escapable-raw-text" {
      0xFE
    } else if kind == "normal" {
      0xFF
    } else {
      assert(false, message: "invalid HTML tag kind for <" + tag-name + "> (expected void, raw-text, escapable-raw-text or normal)")
    })
  }

  // Transforms the following:
  // ```md
  // ---
  // frontmatter
  // ---
  // content
  // ```
  // into the tuple (frontmatter, content) of type (str, str).
  //
  // The frontmatter is left as a string to let the user
  // decide the metadata format i.e. yaml, toml, etc.
  //
  // A YAML metadata block is a valid YAML object,
  // [1] delimited by a line of three hyphens (---) at the top
  // [2] and a line of three hyphens (---) or three dots (...) at the bottom.
  // [3] The initial line --- must not be followed by a blank line.
  //
  // A TOML metadata block is the same, but with +++ instead of --- (and ... disallowed).
  //
  // Reference: https://pandoc.org/demo/example33/8.10-metadata-blocks.html
  //            https://docs.rs/pulldown-cmark/latest/pulldown_cmark/struct.Options.html#associatedconstant.ENABLE_PLUSES_DELIMITED_METADATA_BLOCKS
  let extract-frontmatter(s, pluses: false) = {
    let original = s
    let (start, end) = if pluses {
      ("\\+\\+\\+", "\\+\\+\\+")
    } else {
      ("---", "(---|\.\.\.)")
    }

    let start-match = s.match(regex("^" + start + "[ \t\r]*\n"))
    if start-match == none {
      return ("", original)
    }
    s = s.slice(start-match.end)

    if s.starts-with(regex("[ \t\r]*\n")) {
      return ("", original)
    }

    let end-match = s.match(regex("\n"+ end +"[ \t\r]*(\n|$)"))
    if end-match == none {
      return ("", original)
    }

    return (s.slice(0, end-match.start), s.slice(end-match.end))
  }

  let (frontmatter, markdown) = {
    if metadata-block == "frontmatter-raw" or metadata-block == "frontmatter-yaml" {
      extract-frontmatter(markdown, pluses: false)
    } else if metadata-block == "frontmatter-pluses" or metadata-block == "frontmatter-toml" {
      extract-frontmatter(markdown, pluses: true)
    } else if metadata-block == none {
      (none, markdown)
    } else {
      let message = "invalid metadata-block value `" + metadata-block + "` (expected `frontmatter-raw`, `frontmatter-yaml`, `frontmatter-pluses` or `frontmatter-toml`)"
      assert(false, message: message)
    }
  }
  if metadata-block == "frontmatter-yaml" {
    frontmatter = yaml(bytes(frontmatter))
  } else if metadata-block == "frontmatter-toml" {
    frontmatter = toml(bytes(frontmatter))
  }

  let rendered = str(_p.render(bytes(markdown), bytes(options-bytes)))

  let body = if show-source {
    raw(rendered, block: true, lang: "typ")
  } else {
    eval(rendered, mode: "markup", scope: scope)
  }

  (frontmatter, body)
}

#let render(
  markdown,
  smart-punctuation: true,
  math: none,
  task-list-marker: none,
  h1-level: 1,
  set-document-title: true,
  raw-typst: true,
  html: (:),
  label-prefix: "",
  prefix-label-uses: true,
  heading-labels: "github",
  scope: (:),
  show-source: false,
  blockquote: none,
) = {
  let (meta, body) = render-with-metadata(
    markdown,
    smart-punctuation: smart-punctuation,
    math: math,
    task-list-marker: task-list-marker,
    h1-level: h1-level,
    set-document-title: set-document-title,
    raw-typst: raw-typst,
    html: html,
    label-prefix: label-prefix,
    prefix-label-uses: prefix-label-uses,
    heading-labels: heading-labels,
    scope: scope,
    show-source: show-source,
    blockquote: blockquote,
    metadata-block: none,
  )
  body
}
