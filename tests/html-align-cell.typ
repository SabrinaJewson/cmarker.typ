#import "/test-runner/common.typ": run-cmarker

// Typst does not emit the alignment of table cells, so we insert an inert `<span>` that has it.
#show table.cell: it => if it.align == auto { it } else {
  let fields = it.fields()
  let _ = fields.remove("body")
  fields.insert("align", auto)
  table.cell(..fields, {
    html.elem("span", attrs: (data-align: repr(it.align)))
    it.body
  })
}

#run-cmarker("<table><tr><th align=\"center\">Centred head</th><th>Head</th></tr><tr><td>Cell</td><td align=\"center\">Centred cell</td></tr></table>")
