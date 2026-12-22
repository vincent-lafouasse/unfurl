# unfurl's s-expression dialect

This document specifies the lexer: which bytes form which tokens, and which errors are reported. The grammar above tokens is not specified yet.

The earlier TOML dialect is in [toml/dialect.md](toml/dialect.md). It is planned again, but not current.

Two parts of this document are planned but not implemented yet: [unsigned](#unsigned) tokens and `'` digit separators. Until then, `0xff` is a malformed atom, and `'` is not an atom byte.

## Encoding

The input is a sequence of bytes. Outside strings and comments, only ASCII is meaningful. Inside strings and comments, any byte is allowed (see [Strings](#strings) and [Comments](#comments)).

The only line terminator is `\n`. CRLF input works: outside strings `\r` is whitespace, and inside comments it is part of the comment.

## Tokens

| token | form |
|---|---|
| left paren | `(` |
| right paren | `)` |
| identifier | `[A-Za-z_][A-Za-z0-9_]*` |
| integer | `0` or `-?[1-9][0-9]*`, any magnitude, see [Integers](#integers) |
| unsigned | `0x` hex digits or `0b` binary digits, any magnitude, planned, see [Unsigned](#unsigned) |
| string | `"` … `"`, see [Strings](#strings) |
| eof | end of input |

Whitespace is space, `\t`, `\r` and `\n`. Vertical tab and form feed are not whitespace.

```
(foo 123 -4 "bar")   ; ( foo 123 -4 "bar" )
_a_b                  ; identifier
0  -42  123456789012345678901234567890   ; integers
0xff  0b101                               ; unsigned (planned)
```

There are no floats.

## Atoms

An atom is a maximal run of letters, digits, `_`, `-` and `'`. The run is read as an unsigned if it starts with `0x`, `0X`, `0b` or `0B`, as an integer if it starts with a digit or `-`, and as an identifier otherwise. An integer or identifier run that is invalid is a malformed atom, and the whole run is its lexeme. Unsigned errors follow [Unsigned](#unsigned).

```
00       ; malformedAtom 00
0123     ; malformedAtom 0123
-0       ; malformedAtom -0
-        ; malformedAtom -
-x       ; malformedAtom -x
-1a      ; malformedAtom -1a
123abc   ; malformedAtom 123abc
a-b      ; malformedAtom a-b
--out    ; malformedAtom --out
+5       ; unrecognizedChar +    (no unary plus)
a'       ; malformedAtom a'
'1       ; malformedAtom '1
1.5      ; malformedAtom 1.      (no floats)
```

## Integers

Integers are signed decimal, with no bound at lexing time: range checks happen after lexing. Leading zeros and `-0` are rejected.

Planned: C23 digit separators are allowed, a `'` between two digits, as in `1'000'000`. A separator that is leading, trailing or doubled makes the run a malformed atom.

```
1'000'000   ; integer 1000000
-1'000      ; integer -1000
1''0        ; malformedAtom 1''0
1'          ; malformedAtom 1'
```

## Unsigned

Planned, not implemented yet.

An unsigned is `0x` or `0X` followed by hex digits (either case), or `0b` or `0B` followed by binary digits. It is never negative, has no suffix, and has no bound at lexing time. Leading zeros after the prefix are allowed.

C23 digit separators are allowed between digits, as for integers, but not right after the prefix.

Lexing stops at the first letter, digit, `_`, `-` or `'` that is not valid at its position, and reports `malformedUnsigned` with the lexeme up to and including that byte. If the run ends with no digits, or on a `'`, it is `malformedUnsigned` with the whole run as its lexeme. A valid unsigned followed by any other non-separator byte is a malformed atom (see [Separators](#separators)).

```
0xFF            ; unsigned 255
0XaB            ; unsigned 171
0x00ff          ; unsigned 255
0b0001          ; unsigned 1
0xFFFF'FFFF     ; unsigned 4294967295
0x              ; malformedUnsigned 0x
0b              ; malformedUnsigned 0b
0xgg            ; malformedUnsigned 0xg
0x1g2           ; malformedUnsigned 0x1g
0b102           ; malformedUnsigned 0b102
0x'1            ; malformedUnsigned 0x'
0xF''F          ; malformedUnsigned 0xF''
0xF'            ; malformedUnsigned 0xF'
0x1"a"          ; malformedAtom 0x1"   (valid unsigned, bad separator)
0x1.            ; malformedAtom 0x1.
-0x1            ; malformedAtom -0x1   (read as a negative integer)
```

## Strings

A string runs from `"` to the next unescaped `"`. Its token holds the bytes between the quotes, verbatim: escapes are validated but not decoded.

Inside a string, a raw `\n` is an error. Every other byte, including `\r`, tab, control bytes and non-ASCII (valid UTF-8 or not), is content and is not checked.

```
"a b c"    ; string a b c
""         ; empty string
"é→"       ; string with non-ASCII bytes
"a\nb"     ; string a\nb, the escape kept verbatim
```

A string that reaches end of input or a raw `\n` without a closing `"` is `unterminatedString`, positioned at its opening quote. This takes precedence over any error in its escapes, which are only read once the closing quote is found.

```
"abc        ; unterminatedString 0
(foo "abc   ; unterminatedString 5
"a⏎b"       ; unterminatedString 0   (⏎ is a raw newline)
"\q          ; unterminatedString 0
"\x4⏎"      ; unterminatedString 0
```

## Escapes

An escape starts with `\`.

| escape | byte |
|---|---|
| `\n` | 0x0a |
| `\t` | 0x09 |
| `\r` | 0x0d |
| `\b` | 0x08 |
| `\a` | 0x07 |
| `\v` | 0x0b |
| `\f` | 0x0c |
| `\e` | 0x1b |
| `\\` | 0x5c |
| `\"` | 0x22 |
| `\'` | 0x27 |
| `\xHH` | 0xHH |

`\x` takes exactly two hex digits, in either case. A third digit is ordinary content: `\x412` is `\x41` followed by `2`.

Every other escape is rejected, including two that C accepts:

- octal escapes (`\0`, `\012`);
- `\?`, since trigraphs are not a concern.

Errors stop at the first bad byte and include it in the lexeme. The byte that cuts an escape short is never part of the lexeme.

| input | error |
|---|---|
| `\q`, `\X41`, `\?`, `\` + space | `invalidEscape`, lexeme `\` + that byte |
| `\xg0`, `\x 1` | `invalidEscape`, lexeme `\x` + the bad byte |
| `\x0g` | `invalidEscape`, lexeme `\x0g` |
| `\x` then the closing `"` | `unterminatedEscape`, lexeme `\x` |
| `\x4` then the closing `"` | `unterminatedEscape`, lexeme `\x4` |

`\"` is a valid escape, so `"a\"` is an unterminated string, not an unterminated escape.

There are no line continuations: a `\` followed by a raw `\n` is `unterminatedString`. To split a long string across lines, write consecutive strings separated by whitespace or comments, as in `"abc" "def"`. They lex as separate tokens and the parser joins them. Adjoined strings (`"abc""def"`) are still a malformed atom.

The first error in a string wins: `"\q\z"` reports `\q`.

## Comments

A comment runs from `;` to the next `\n` or end of input. Any byte may appear in it, including `"`, parens, control bytes and invalid UTF-8.

```
(a ; c
 b)        ; ( a b )
abc;c      ; identifier abc, then a comment
```

## Separators

After an atom or a string, the next byte must be a separator: whitespace, `(`, `)`, `;` or end of input.

Any other byte makes the token a malformed atom. Its lexeme runs from the token's start through that byte, and lexing stops there. Only that one byte is included, even if it starts a multi-byte UTF-8 character.

```
abc"123"    ; malformedAtom abc"
(a b"c")    ; malformedAtom b"
1"a"        ; malformedAtom 1"
"abc"def    ; malformedAtom "abc"d
"a"1        ; malformedAtom "a"1
"a""b"      ; malformedAtom "a""
"a"_        ; malformedAtom "a"_
a"b         ; malformedAtom a"     (the string after a is never read)
foo.bar     ; malformedAtom foo.
"a".        ; malformedAtom "a".
"a"(b)      ; string a ( b )
```

## Unrecognized bytes

A byte that cannot start a token is reported immediately:

- an ASCII byte (`#`, `@`, `.`, `+`, control bytes, DEL) gives `unrecognizedChar` with that character;
- a byte that starts a valid UTF-8 sequence gives `unrecognizedChar` with the decoded character;
- any other byte (invalid UTF-8: a stray continuation byte, an overlong encoding, a surrogate, a code point above U+10FFFF, a truncated sequence) gives `malformedCharacter` with the first byte of the bad sequence.

```
#        ; unrecognizedChar #
é        ; unrecognizedChar é
😀       ; unrecognizedChar 😀
0x80        ; raw byte: malformedCharacter 0x80
0xC3 0x28   ; raw bytes: malformedCharacter 0xC3
```

## Errors

| error | payload |
|---|---|
| `unrecognizedChar` | the character |
| `malformedCharacter` | the first byte of the invalid UTF-8 sequence |
| `malformedAtom` | the lexeme |
| `malformedUnsigned` (planned) | the lexeme, from the prefix through the bad byte |
| `unterminatedString` | the byte offset of the opening quote |
| `invalidEscape` | the lexeme, from `\` through the bad byte |
| `unterminatedEscape` | the lexeme, from `\` up to the closing quote |

Lexing stops at the first error.
