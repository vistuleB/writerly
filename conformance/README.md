# Writerly syntax conformance

This directory belongs to the Gleam reference implementation. Keep each example
small enough to show one rule. The `.wly` files are exact UTF-8 input. Preserve
tabs, trailing spaces and the presence or absence of a final newline.

Each row of `cases.tsv` contains a relative path, one tab, and either `invalid`
or a space-separated list of expected line kinds. The kinds are `tag`,
`attribute`, `attribute_comment`, `blank`, `comment`, `text`, `opening`, `code`
and `closing`. A blank line within a fence counts as code. An invalid input
must be rejected, but the diagnostic wording and recovery strategy can vary.

Run `gleam test` in the repository root. For valid inputs it also compares
the parsed tree with the result of serializing and reparsing it. Source
locations may change. The test compares node contents and attribute order,
including duplicates. Handle resolution, completions and other editor
behaviour belong to each extension's own tests.

## Checking another implementation

Check out the repositories as siblings. Run each command in the named
consumer repository after installing its development dependencies.

| Repository | Command |
| --- | --- |
| `writerly-vscode` | `npm run test:conformance` |
| `tree-sitter-writerly` | `npm run test:conformance` |
| `writerly-sublime` | `python3 ../writerly/conformance/run.py tests/conformance.sha256 python3 -B tests/conformance.py` |

Sublime always checks its Python implementation. To also check the native
path, generate the Tree-sitter parser and run `sh tools/build.sh` in
`writerly-sublime` before testing.

## Changing the corpus

Add the example and its manifest row together. Check the Gleam tests first.
Run `python3 conformance/run.py --digest` from the Gleam repository to check
the manifest and print the SHA-256 of its bytes followed by the binary
SHA-256 digest of each input in manifest order. After reviewing the changes,
copy the new digest into each consumer's `test/conformance.sha256`
(`tests/conformance.sha256` in Sublime) and run its suite.

The runner refuses a mismatched corpus before starting the adapter. It sends
a JSON object keyed by case name over standard input. Each value supplies
`source`, the absolute `path` and `kinds` (null for invalid inputs). Adapters
must exit with a nonzero status on failure. Neither the runner nor the
reference parser is a runtime dependency of any consumer.
