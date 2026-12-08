# TextScript — FreePascal Text Manipulation Interpreter

A complete interpreter and CLI tool written in FreePascal (`{$mode objfpc}{$H+}`) for scripting automated edits across text files.

## Files
- `textscript.pas` — CLI entry point (`-o`, `-i`, `-e`, `--dry-run`, `--trace`, `--max-steps`, `-h`)
- `uBuffer.pas` — 1-based line/column text buffer with cursor movement, character/text edits, and find/replace
- `uAST.pas` — Token, expression, statement, and dynamic value definitions
- `uLexer.pas` — Tokenizer with string escape sequences and line/column diagnostics
- `uParser.pas` — Recursive-descent AST parser
- `uInterpreter.pas` — AST evaluator with `IF/ELSEIF/ELSE`, `WHILE`, `FOR`, `REPEAT`, `FOREACH_LINE`, `BREAK`, `CONTINUE`
- `SynHighlighterTextScript.pas` — Lazarus 5.0 `TSynCustomHighlighter` syntax highlighter for SynEdit
- `LANGUAGE_DOCS.md` — Complete language reference manual
- `Makefile` — Build and test automation

## Compile & Run
```bash
make
./textscript examples/csv_to_markdown.tsl examples/sample_data.csv
```
