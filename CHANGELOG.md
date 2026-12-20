# Writerly changelog

Dates follow [Hex publication history](https://hex.pm/packages/writerly) in UTC.
The release links point to the published packages because several early Git tags
precede the corresponding version bump.

## [0.7.1](https://hex.pm/packages/writerly/0.7.1) — 2026-12-20

- `input_lines_to_writerlys` and `string_to_writerlys` now preserve trailing
  blank lines as top-level nodes. Single-root parsing is unchanged.

## [0.7.0](https://hex.pm/packages/writerly/0.7.0) — 2026-12-20

- **Breaking change.** An unescaped tab at the start of a prose line now
  raises `LeadingTab`. Use spaces for indentation. To keep a literal leading
  tab, insert a backslash immediately before it. Code blocks are unchanged.
  Add a `LeadingTab` case if you match exhaustively on `ParseError`.
- Escape a literal element marker at the start of a prose line with `\|>`.
  The serializer adds the escape when needed. Inside fenced code blocks,
  `|>` and `\|>` keep their literal meanings.
- The serializer now uses the parser’s attribute-key rules when deciding
  whether to insert a blank line before an element’s first paragraph.
  For example, `a=b` needs a separator, while `a =b` and `1=x` do not.
- Documented the [Sublime Text extension](https://github.com/vistuleB/writerly-sublime)
  alongside the VS Code extension.
- Added 45 shared syntax cases for the reference parser, Tree-sitter and
  both editor extensions, with round-trip checks for valid inputs.

## [0.6.0](https://hex.pm/packages/writerly/0.6.0) — 2026-10-02

### Breaking changes

- Renamed `writerly_table` to `writerly_debug_table` and made
  `annotate_blames` private. The debug table adds structural annotations
  automatically and labels paragraphs as `Paragraph` instead of `Blurb`.
- Removed `vxml_to_writerlys`. Use `vxml_to_writerly` for one node or
  `vxmls_to_writerlys` for a list.
- Removed `path_selector_from_only_paths`. Pass a predicate of type
  `fn(String) -> Bool` directly to `assemble_input_lines_with_path_selector`.
  It receives relative file paths.

### Documentation

- Clarified which files participate in multi-file assembly, when assembly
  returns `NoFilesFound`, and how to access the directory tree and source lines.
- Added an API overview and examples of serialization and diagnostics.

## [0.5.1](https://hex.pm/packages/writerly/0.5.1) — 2026-09-21

- Documented and tested how Writerly preserves LaTeX commands and math
  delimiters as ordinary text. Added examples of escaping indentation for
  aligned equations. The parser was unchanged.

## [0.5.0](https://hex.pm/packages/writerly/0.5.0) — 2026-09-05

- Added the Writerly logo to the README. No library changes.

## [0.4.1](https://hex.pm/packages/writerly/0.4.1) — 2026-09-05

- Updated the README link to the VS Code Marketplace listing. No library changes.

## [0.4.0](https://hex.pm/packages/writerly/0.4.0) — 2026-09-04

- **Breaking dependency change.** Writerly now requires VXML 2.x.
- Removed unnecessary escapes from the regular expressions for tag names
  and attribute keys. The allowed characters stayed the same.
- Updated the parsing example to show how the source path is used for
  location tracking.

## [0.3.0](https://hex.pm/packages/writerly/0.3.0) — 2026-09-03

- Clarified that blank lines have their own node type in the parsed tree.
  No library changes.

## [0.2.0](https://hex.pm/packages/writerly/0.2.0) — 2026-09-02

### Breaking changes

- VXML-to-Writerly conversion, serialization, and diagnostic table helpers
  now return `Result` values with a `SerializationError` on failure.
  Callers can handle malformed reserved VXML nodes, empty text nodes,
  empty paragraphs or comments, and duplicate code-block info prefixes.
- Renamed `code_block_info_string_attribute_key` to
  `code_block_info_string_prefix_attribute_key`. The corresponding VXML
  attribute changed from `WriterlyCodeBlockInfoString` to
  `WriterlyCodeBlockInfoStringPrefix`.
- Renamed the parse error `ExcessiveLeadingAttributeSpaces` to
  `ExcessiveLeadingAttributeWhitespace`.

### Syntax and dependencies

- Preserved leading spaces and tabs in attribute values and code-fence
  annotations while trimming trailing spaces and tabs. Both parsing and
  serialization enforce a limit of 100 leading spaces or tabs per value.
- Raised the minimum VXML version from 1.0.6 to 1.0.9.
- Expanded the syntax reference with line classification, escape rules,
  and the handle grammar.

## [0.1.1](https://hex.pm/packages/writerly/0.1.1) — 2026-09-02

- Expanded the introduction and examples, explained how projects assign
  meaning to tags through desugaring, and linked to the VS Code extension.
  No library changes.

## [0.1.0](https://hex.pm/packages/writerly/0.1.0) — 2026-09-01

- Initial Hex release of the Gleam reference implementation. It parses
  Writerly source, assembles multi-file documents, converts between Writerly
  and VXML, and serializes Writerly trees back to source.
