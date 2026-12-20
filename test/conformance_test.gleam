import gleam/list
import gleam/string
import simplifile
import vxml.{Attr, Line}
import vxml/blame.{no_blame}
import writerly as w

fn kinds(node: w.Writerly) -> List(String) {
  case node {
    w.BlankLine(_) -> ["blank"]
    w.Paragraph(_, lines) -> list.map(lines, fn(_) { "text" })
    w.Comment(_, lines) -> list.map(lines, fn(_) { "comment" })
    w.CodeBlock(_, _, lines) ->
      ["opening", ..list.map(lines, fn(_) { "code" })]
      |> list.append(["closing"])
    w.Tag(_, _, attrs, children) -> {
      let keys =
        list.map(attrs, fn(a) {
          case w.is_commented_attribute_key(a.key) {
            True -> "attribute_comment"
            False -> "attribute"
          }
        })
      ["tag", ..keys] |> list.append(list.flat_map(children, kinds))
    }
  }
}

fn lines(items) {
  list.map(items, fn(l) {
    let Line(_, text) = l
    Line(no_blame, text)
  })
}

fn attrs(items) {
  list.map(items, fn(a) {
    let Attr(_, key, value) = a
    Attr(no_blame, key, value)
  })
}

// Serialization may change source positions, but must preserve node contents.
fn normalize(node) {
  case node {
    w.BlankLine(_) -> w.BlankLine(no_blame)
    w.Paragraph(_, ls) -> w.Paragraph(no_blame, lines(ls))
    w.Comment(_, ls) -> w.Comment(no_blame, lines(ls))
    w.CodeBlock(_, as_, ls) -> w.CodeBlock(no_blame, attrs(as_), lines(ls))
    w.Tag(_, name, as_, children) ->
      w.Tag(no_blame, name, attrs(as_), list.map(children, normalize))
  }
}

pub fn conformance_test() {
  let assert Ok(manifest) = simplifile.read("conformance/cases.tsv")
  use row <- list.each(string.split(string.trim_end(manifest), "\n"))
  let assert [path, expected] = string.split(row, "\t")
  let assert Ok(source) = simplifile.read("conformance/" <> path)
  case w.string_to_writerlys(source, path) {
    Error(_) -> {
      assert expected == "invalid" as path
    }
    Ok(nodes) -> {
      assert list.flat_map(nodes, kinds) == string.split(expected, " ") as path
      let assert Ok(serialized) = w.writerlys_to_string(nodes) as path
      let assert Ok(parsed) = w.string_to_writerlys(serialized, path) as path
      assert list.map(parsed, normalize) == list.map(nodes, normalize) as path
    }
  }
}
