# TextScript Language Documentation (FreePascal Edition)

TextScript is a procedural, line-and-column-oriented scripting language designed for deterministic text file manipulation. Its interpreter is written in standard FreePascal (`{$mode objfpc}{$H+}`) with zero external dependencies.

---

## 1. Execution Model & Cursor Geometry

TextScript loads an entire text file into a 1-based line buffer (`TTextBuffer`).

- **Line Indexing (`LINE`)**: `1` through `LINE_COUNT` (always at least 1 line).
- **Column Indexing (`COL`)**: `1` through `LINE_LEN + 1`.
  - Column `1` is before the first character on the line (`AT_SOL = true`).
  - Column `LINE_LEN + 1` is immediately after the last character on the line (`AT_EOL = true`).
- **Clamping**: Movement commands automatically clamp `LINE` and `COL` to valid buffer boundaries.
- **Case Insensitivity**: Keywords, command names, variable names, and built-in function names are case-insensitive (`GOTO`, `goto`, `GoTo` are identical). String literals remain case-sensitive.

---

## 2. Lexical Rules & Data Types

### Comments and Separators
- Line comments start with `#` or `//` and continue to the end of the line.
- Statements are separated by newlines or `;`.

### Data Types
1. **Integer (`Int64`)**: Whole numbers (`0`, `42`, `-5`).
2. **String (`string`)**: Double-quoted `"..."` or single-quoted `'...'` text. Supports escape sequences: `\n` (newline), `\r` (CR), `\t` (tab), `\\`, `\"`, `\'`.
3. **Boolean (`Boolean`)**: `TRUE` or `FALSE`.

### Variables & Assignment
```text
SET count = 0
LET prefix = "> "
SET total = count + 10
```

### Operators
- **Arithmetic**: `+`, `-`, `*`, `/` (integer division), `MOD`
- **String Concatenation**: `+` (when either operand is a string)
- **Comparison**: `=`, `==`, `!=`, `<>`, `<`, `<=`, `>`, `>=`
- **Logical**: `AND`, `OR`, `NOT` (with short-circuit evaluation)

---

## 3. Built-in Read-Only State & Functions

### Buffer State Variables
| Identifier | Type | Description |
| :--- | :--- | :--- |
| `LINE` | Integer | Current 1-based cursor line |
| `COL` | Integer | Current 1-based cursor column |
| `LINE_COUNT` / `LINES` | Integer | Total number of lines in the buffer |
| `LINE_LEN` | Integer | Character length of the current line |
| `AT_EOF` | Boolean | `TRUE` if at end of the last line |
| `AT_EOL` | Boolean | `TRUE` if `COL > LINE_LEN` |
| `AT_SOL` | Boolean | `TRUE` if `COL = 1` |
| `FOUND` | Boolean | `TRUE` if the last `FIND*` or `REPLACE` succeeded |
| `FOUND_END_COL` | Integer | 1-based column immediately after the last matched text (`0` if not found) |
| `REPLACED` | Integer | Replacement count from the last `REPLACE*` command |
| `CUR_CHAR` | String | Single character at `(LINE, COL)`, or `""` at EOL |
| `CUR_LINE` | String | Full text of the current line |

### Built-in Functions
| Function | Returns | Description |
| :--- | :--- | :--- |
| `LEN(s)` | Integer | Length of string `s` |
| `UPPER(s)` | String | Converts `s` to uppercase |
| `LOWER(s)` | String | Converts `s` to lowercase |
| `TRIM(s)` | String | Strips leading/trailing whitespace |
| `SUBSTR(s, start [, len])` | String | 1-based substring extraction |
| `CONTAINS(s, sub)` | Boolean | `TRUE` if `sub` appears in `s` |
| `STARTS_WITH(s, prefix)` | Boolean | `TRUE` if `s` starts with `prefix` |
| `ENDS_WITH(s, suffix)` | Boolean | `TRUE` if `s` ends with `suffix` |
| `POS(sub, s)` | Integer | 1-based index of `sub` in `s`, or `0` |
| `STR(val)` | String | Converts any value to string |
| `INT(val)` | Integer | Parses string/bool as integer |
| `CHR(code)` | String | Single character for byte `0..255` |
| `UTF8_CHR(cp)` / `UCHR(cp)` | String | Encodes Unicode code point (`0..$10FFFF`, excluding surrogates; integer or `"U+..."` / `"0x..."` / `"$..."`) as a UTF-8 character |
| `ORD(s)` | Integer | ASCII byte code of first character |
| `GET_LINE(n)` | String | Returns text of 1-based line `n` |

---

## 4. Command Reference

### Whole-Text Movement
- `TOP` — Move cursor to `(1, 1)`.
- `BOTTOM` — Move cursor to end of the last line.
- `GOTO line, col` — Jump to `(line, col)` (clamped).
- `GOTO_LINE line` (alias `GOTOLINE`) — Move to `line`, keeping `COL` clamped.
- `GOTO_COL col` (alias `GOTOCOL`) — Move to `col` on current line.
- `MOVE_UP [n]` (alias `UP`) — Move up `n` lines (default `1`).
- `MOVE_DOWN [n]` (alias `DOWN`) — Move down `n` lines (default `1`).
- `NEXT_LINE` — Move to column 1 of next line (or EOL if on last line).
- `PREV_LINE` — Move to column 1 of previous line.

### Current-Row Movement
- `LINE_START` (alias `HOME`) — Move to column 1 of current line.
- `LINE_END` (alias `END`) — Move to `LINE_LEN + 1` of current line.
- `MOVE_LEFT [n]` (alias `LEFT`) — Move left `n` columns within current line.
- `MOVE_RIGHT [n]` (alias `RIGHT`) — Move right `n` columns within current line.
- `NEXT_WORD [n]` — Advance forward `n` word boundaries (crosses lines).
- `PREV_WORD [n]` — Move backward `n` word boundaries (crosses lines).
- `SKIP_WS` — Advance `COL` past spaces and tabs on the current line.

### Text & Character Editing
- `INSERT text` — Insert `text` at `(LINE, COL)` and advance cursor past it. Supports `\n` to split lines.
- `INSERT_CHAR charOrCode` — Insert a single character (first character / UTF-8 sequence of string, or ASCII byte if integer).
- `NEWLINE` — Split current line at `(LINE, COL)` and move to `(LINE+1, 1)`.
- `INSERT_LINE text` — Insert a new line directly below the current line and move to it.
- `PREPEND_LINE text` — Insert a new line directly above the current line and move to it.
- `APPEND_LINE text` — Append a new line to the end of the file and move to its end.
- `DELETE_CHAR [n]` (aliases `DEL_CHAR`, `DELETE`) — Delete `n` characters forward from cursor (joins next line at EOL).
- `BACKSPACE [n]` — Delete `n` characters before cursor (joins previous line at SOL).
- `DELETE_LINE [n]` — Delete `n` lines starting at `LINE`.
- `CLEAR_LINE` — Empty the current line and set `COL = 1`.
- `TRIM_LINE` — Trim leading and trailing whitespace on the current line.

### Find & Replace
- `FIND needle` (alias `FIND_NEXT`) — Search forward from `(LINE, COL)` for `needle`. Moves cursor to match start and sets `FOUND = TRUE` (or leaves cursor unchanged and sets `FOUND = FALSE`).
- `FIND_PREV needle` — Search backward before `(LINE, COL)`.
- `FIND_IN_LINE needle` — Search forward on the current line only.
- `REPLACE old, new` — Find next occurrence of `old` from cursor and replace it with `new`; advances cursor after `new`, sets `FOUND` and `REPLACED`.
- `REPLACE_ALL old, new` — Replace every occurrence of `old` in the entire buffer; sets `REPLACED` to the total replacement count.
- `REPLACE_LINE old, new` — Replace every occurrence of `old` on the current line; sets `REPLACED`.

### Diagnostics
- `PRINT expr` — Write a diagnostic message to `stderr` (does not alter text buffer).

---

## 5. Control Flow

### Conditionals
```text
IF CONTAINS(CUR_LINE, "WARN") THEN
  LINE_START
  INSERT "[WARNING] "
ELSEIF CONTAINS(CUR_LINE, "ERR") THEN
  LINE_START
  INSERT "[CRITICAL] "
ELSE
  PRINT "Line " + STR(LINE) + " ok"
ENDIF
```

### Loops
1. **`WHILE` Loop**
```text
TOP
FIND "TODO:"
WHILE FOUND DO
  REPLACE "TODO:", "DONE:"
  FIND "TODO:"
ENDWHILE
```

2. **`FOR` Loop**
```text
FOR i = 1 TO 5 STEP 1 DO
  APPEND_LINE "# Section " + STR(i)
ENDFOR
```

3. **`REPEAT` Loop**
```text
LINE_START
REPEAT 4 TIMES
  INSERT_CHAR " "
ENDREPEAT
```

4. **`FOREACH_LINE` Loop**
Automatically visits every line in the buffer sequentially (safe even when inserting or deleting lines):
```text
FOREACH_LINE
  TRIM_LINE
  IF CUR_LINE = "" THEN
    DELETE_LINE
  ENDIF
ENDFOREACH
```

Use `BREAK` to exit the innermost loop immediately, or `CONTINUE` to skip to the next iteration.

---

## 6. CLI Usage (`textscript`)

### Building with FreePascal
```bash
cd pascal
make
```

### Running Scripts
```bash
# Output transformed file to stdout
./textscript examples/normalize_log.tsl examples/sample_log.txt

# Write output to a new file
./textscript -o cleaned.txt examples/normalize_log.tsl examples/sample_log.txt

# Modify file in-place
./textscript -i examples/add_line_numbers.tsl target.txt

# Run an inline one-liner with execution trace
./textscript --trace -e 'REPLACE_ALL "foo", "bar"' input.txt
```

### Exit Codes
| Code | Meaning |
| :--- | :--- |
| `0` | Success |
| `1` | Invalid CLI arguments or I/O error |
| `2` | Script or input file not found |
| `3` | Lexer error (invalid token / unterminated string) |
| `4` | Parser syntax error |
| `5` | Runtime error (undefined variable, division by zero, step limit exceeded) |
