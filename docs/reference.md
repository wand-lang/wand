# wand language reference

The complete language: syntax, types, the standard library, and the tools.
For what wand is and why, see the [README](../README.md).

---

## Contents

- [Quick start](#quick-start)
- [Primitives](#primitives)
- [Lexical domain types](#lexical-domain-types)
- [Let bindings](#let-bindings)
- [Functions](#functions)
- [If expressions](#if-expressions)
- [Pipeline](#pipeline)
- [Sequencing](#sequencing)
- [Pattern matching](#pattern-matching)
- [Tuples](#tuples)
- [Lists](#lists)
- [Maps](#maps)
- [Shell execution](#shell-execution)
- [Glob](#glob)
- [Regular expressions](#regular-expressions)
- [Errors and `try`](#errors-and-try)
- [Effects](#effects)
- [Manifests](#manifests)
- [Effect handlers](#effect-handlers)
- [Resource brackets](#resource-brackets)
- [Decoders](#decoders)
- [Contracts](#contracts)
- [Typed holes](#typed-holes)
- [Type definitions](#type-definitions)
- [Generics](#generics)
- [Interfaces](#interfaces)
- [Type inference](#type-inference)
- [Type annotations](#type-annotations)
- [Imports](#imports)
- [Packages](#packages)
- [Current standard library](#current-standard-library)
  - [Three collections, and where they differ](#three-collections-and-where-they-differ)
  - [List](#list) · [String](#string) · [Regex](#regex) · [Map](#map) · [FS](#fs) · [Resource](#resource) · [Stream](#stream) · [Path](#path) · [IO](#io) · [Bool](#bool) · [Float](#float) · [Int](#int) · [DateTime](#datetime) · [Clock](#clock) · [Random](#random) · [Proc](#proc) · [HTTP](#http) · [Net](#net) · [Env](#env) · [CSV](#csv) · [JSON](#json) · [TOML](#toml) · [YAML](#yaml) · [Duration](#duration) · [Size](#size) · [Port](#port) · [Version](#version) · [Glob](#glob) · [IPv4](#ipv4) · [CIDR](#cidr) · [URL](#url) · [Par](#par) · [Shared](#shared) · [Shell](#shell) · [Decode](#decode) · [Args](#args) · [Hash](#hash) · [Base64](#base64) · [Test](#test) · [Option](#option) · [Result](#result) · [Wand](#wand)
- [Testing](#testing)
- [Comments](#comments)
- [Style for scripts](#style-for-scripts)
- [REPL and CLI](#repl-and-cli)
- [Building](#building)

---

## Quick start

### Install

On a laptop, one line installs `wand` in `~/.local/bin`, with no sudo. The
script finds the platform, verifies the checksum and runs the binary once.
Set `WAND_VERSION` to pin a release, and `WAND_INSTALL_DIR` to choose the
directory:

```sh
curl -fsSL https://raw.githubusercontent.com/wand-lang/wand/main/install.sh | sh
```

Without curl, take the archive for your platform from the
[releases page](https://github.com/wand-lang/wand/releases) and unpack it. It
holds one binary and nothing else. Each release has static Linux builds
(x86_64, aarch64) and macOS builds (aarch64, x86_64). To build from source,
read [Building](#building).

### Run

```sh
wand script.wand             # run a script
wand --dry-run deploy.wand   # report what it would change, without doing it
wand --trace deploy.wand     # run it, reporting each effect as it happens
wand i                       # interactive session
wand -e "1 + 2"              # evaluate an expression
wand t script.wand           # typecheck a file without running it
wand t .                     # typecheck every .wand file from here down
wand d "List.map"            # show doc string
wand d ShellResult           # a type: its fields or its constructors
wand d                       # list the modules in scope
wand d --index               # every module's members, with signatures
wand f script.wand           # format a file in place
wand f .                     # format every .wand file from here down
wand s                       # run every test_*.wand from here down
wand h                       # help
wand v                       # print the version
```

---

## Primitives

```ocaml
42          -- Int
3.14        -- Float
"hello"     -- String
true        -- Bool
()          -- Unit
```

`Int` is a machine word. It holds `-4611686018427387904` to
`4611686018427387903`. A literal outside that range is a lex error.
Arithmetic that goes outside it is a runtime error. The value does not wrap
around:

```ocaml
4611686018427387903 + 1
-- runtime error: integer overflow in '+':
--   Int holds -4611686018427387904 to 4611686018427387903
```

This is a runtime error, not the `Raise` effect. Division by zero is the
same. Any `+` can overflow. To track it, wand would put `Raise` on every
function that adds two numbers.

A `Size` is a count of bytes and a `Duration` a count of milliseconds, each
held in an `Int`, so adding two of either answers the same way. A sum past
the end is an error, never a negative size.

Arithmetic (`+ - * /` and unary `-`) has one spelling for `Int` and for
`Float`. An expression holds one numeric type. wand never mixes the two for
you. `1.5 + 1` is a type error, and the error names the functions that
convert. [`Float`](#float) holds them. `%` accepts `Int` only. A function
that does not pin its numbers accepts both:

```ocaml
let square x = x * x     -- square : 'a: Num -> 'a
(square 2, square 1.5)   -- (4, 2.25) : (Int, Float) — each call picks its type
```

`'a: Num` is a type variable carrying a constraint: one type, `Int` or
`Float`, decided at the use site. The constraint is written where the
variable is first met and the variable alone after that, so a signature says
which of its types are the same one. `Num` written without a variable is the
same constraint with no name to tell it from another, which is all a
signature with one of them needs.
Float division does not raise: `1.0 / 0.0` is infinity, as IEEE 754 says.
Int division keeps its check.

### Adding and `Add`

`+` and `-` take one more constraint than `*` and `/` do. A `Size` and a
`Duration` are quantities: two of them add to a third of the same type.

```ocaml
100MB + 4KB     -- 100004000B : Size
1h + 30min      -- 1h30m : Duration
let sum a b = a + b     -- sum : 'a: Add -> 'a -> 'a
```

`Add` is `Int`, `Float`, `Size` or `Duration`, and every `Num` is an `Add`.
Multiplication is not in it: a `Size` times a `Size` is not a `Size`, and
scaling one by a number is a third type in the operator, which
[`Duration.scale`](#duration) does under a name instead.

A sum of sizes is written in bytes, because a `Size` holds one unit and
`100MB + 4KB` fills two. [`Size.format`](#size) is the readable spelling.
Neither type has a value below zero, so a subtraction that would go under
floors there: `5s - 10s` is `0s`.

### Joining and `Concat`

`++` joins two strings or two lists. The two sides and the result are one
type, decided at the use site, as for `+`:

```ocaml
"foo" ++ "bar"          -- "foobar"
[1, 2] ++ [3]           -- [1, 2, 3]
let join a b = a ++ b   -- join : 'a: Concat -> 'a -> 'a
(join "a" "b", join [1] [2])   -- ("ab", [1, 2])
```

`Concat` is `String` or `List 'a`. A string and a list do not join, and
neither does any other type:

```ocaml
"a" ++ [1]
-- type error: '++' joins two strings or two lists, not a String and a List Int
1 ++ 2
-- type error: '++' joins two strings or two lists, and this is Int
```

Joining two lists copies the left list once and shares the right one, so
`xs ++ ys` takes time in the length of `xs`. [`List.concat`](#list) is the
same join as a function.

### Comparison and `Ord`

`==` and `!=` compare any two values of one type. `<`, `>`, `<=` and `>=`
take an `Ord`, short for ordered: a type that wand orders. These eleven are
ordered:

```text
Int   Float   String
Duration   DateTime
Size   Version   Port   IPv4   CIDR
Path
```

A type outside that set is a type error where it is written, not a failure
during the run:

```ocaml
r/a/ < r/b/
-- type error: Regex is not ordered, so it cannot be compared with < > <= >=
```

`Ord` is a constraint, as `Num` is, so a function that only compares stays
polymorphic:

```ocaml
let later a b = if a < b then b else a     -- later : 'a: Ord -> 'a -> 'a
```

The four functions people write out of those operators -- `max`, `min`,
`clamp` and `between?` -- are on each of the eleven types rather than in a
module of their own, so the place you look for one is the type in your
hand:

```ocaml
Int.max 3 7                     -- 7
Duration.max 30s 2min           -- 2min
Version.max 1.9.0 1.10.0        -- 1.10.0, by precedence
Size.min 4KB 100MB              -- 4KB
```

`clamp` and `between?` take the low bound, then the high, then the value, so
the value can arrive from a pipeline. Both bounds are included:

```ocaml
Int.clamp 0 10 42               -- 10
Duration.clamp 1s 30s 5min      -- 30s
Int.between? 1 10 10            -- true
```

Each reads the value rather than the text it was written as, so they answer
about instants, byte counts and version precedence rather than about
spelling. For the largest of a list rather than of two values,
[`List.max`](#list) is the same idea folded.

The constraints nest: every `Num` is an `Add`, and every `Add` is an `Ord`.
A variable that is more than one of them is the narrowest.
[`Concat`](#joining-and-concat) is not in that line. A variable that is
both `Concat` and `Ord` is a `String`, the one type in both. A variable
that is both `Concat` and `Add` is a type error.

**`List.sort` orders more than `<` does.** It takes a list of any type, so
sorting is available where the operator is not:

```ocaml
List.sort [(2, "a"), (1, "b")]      -- [(1, "b"), (2, "a")]
(1, "b") < (2, "a")                 -- type error: not ordered
```

Where a type is one of the eleven, sorting reads the value, exactly as `<`
does. Everything else sorts by its shape: a tuple and a list read left to
right, and **a variant sorts by its declaration** — a constructor sorts
where it was written, not where its name falls in the alphabet.

```ocaml
type Prio = Low | Medium | High
List.sort [High, Low, Medium]       -- [Low, Medium, High]
```

So renaming a constructor does not move values, and the order a reader sees
in the declaration is the order they come back in. `Option` and `Result`
declare their absent and failed cases first, so `None` sorts before `Some`
and `Error` before `Ok`. Two functions have no order and say so.

For an order the shape does not give, `List.sort_by` takes the key. For
only the first n in that order, `List.smallest_by n f xs` and
`List.greatest_by n f xs` keep n elements while they read, and do not sort
the whole list; `Stream.smallest_by` and `Stream.greatest_by` do the same
over a stream, in the memory of n elements.

**A comparison is on the value, not on the text it was written as.** A
`Duration` is a sum of units, and a `DateTime` carries an offset, so one
value has more than one spelling. Equality reads it the same way:

```ocaml
90s > 1min                                        -- true
60s == 1min                                       -- true
2024-01-15T20:00:00+05:30 == 2024-01-15T14:30:00Z -- true, one instant
```

A `DateTime` with no offset is read as UTC.

A `Path` is read the same way, and one file has several spellings:

```ocaml
/a/b == /a//b          -- true
/a/b == /a/./b         -- true
/a/b == /a/b/          -- true
```

Repeated separators, `.` segments and a trailing separator do not change
which file a path names, so two paths that differ only there are one path.
`./b` and `b` are one path for the same reason.

Three things a comparison will not do, because each would make it claim more
than it knows:

- **It does not resolve `..`.** `/a/c/../b` is `/a/b` only while `c` is not a
  symlink. Saying two paths are equal when they may be different files is
  worse than saying nothing. `Path.normalize` resolves `..` and says in its
  own doc that it is text only; it answers a different question.
- **It does not fold case.** Whether `/A/b` and `/a/b` are one file is a
  property of the filesystem, not of the text.
- **It does not make a relative path absolute.** That needs the working
  directory, and a comparison that performs an effect to answer is not one
  wand should have.

So `/a/c/../b`, `/A/b` and `./b` are each unequal to `/a/b`.

`Path.to_string` gives back the text that was written. Nothing rewrites a
literal; the comparison computes the form and the value keeps its spelling,
as a `DateTime` does.

`Glob`, `URL` and `Regex` are not ordered, and each for its own reason. A
glob has no normal form worth the word: `*.wand` and `./*.wand` mean
different things by wand's own rule. A URL's normal form is a specification
of its own — default ports, percent-encoding, host case against path case —
and `URL` already has an accessor for every part, so a script that wants to
compare origins can compare origins. Two regexes that match the same strings
can be written a dozen ways, so text order across them means nothing.

The other three read the same way, and each is a case where the text order
is wrong:

```ocaml
1GB > 999MB                       -- true; a KB is 1000 bytes, as SI says
1.10.0 > 1.9.0                    -- true; the numbers are numbers
10.0.0.10 > 10.0.0.9              -- true; the address is its 32 bits
1000B == 1KB                      -- true
```

`Version` follows [semver precedence][semver]: a version with a prerelease
is below the same version without one, and two prereleases compare
identifier by identifier, a number against a number numerically and a
number below a word. So
`1.2.3-alpha.1 < 1.2.3-alpha.2 < 1.2.3-beta < 1.2.3`.

`List.sort` reads a value the same way, so sorting these types answers with
the order above rather than with the order of their text.

Not ordered: `Path` and `Glob`, because text order reads as tree order and
is not; `URL`, which has no natural one; `Regex`; `Bool`; and the
containers.

[semver]: https://semver.org/spec/v2.0.0.html

String interpolation with `%{...}`, which takes any expression:

```ocaml
let name = "world"
"hello, %{name}!"        -- "hello, world!"
"1 + 1 = %{1 + 1}"       -- "1 + 1 = 2"
"home is %{$HOME}"       -- reads the environment, like any other expression
```

`$` is not special in a string. A string that holds shell or Make source
keeps it. This is what you want when something else expands the string:

```ocaml
"export PATH=$HOME/bin:$PATH"   -- exactly those characters
```

For the literal text `%{`, escape the percent: `"\%{not an interpolation}"`.

A byte is written `\x` and two hex digits. A `String` is bytes, and a byte
that is no character has no other spelling. `wand f` keeps it, and writes a
valid UTF-8 character as itself:

```ocaml
"\xff\xfb\x01"           -- three bytes: a telnet command
"caf\xc3\xa9"            -- "café", which wand f writes as such
```

A character is written `\u{...}` with its code point in hex, and the string
holds its UTF-8 bytes. `wand f` writes a visible character as itself, and a
character that shows nothing or moves the text around it -- a bidirectional
control, a zero-width space -- as the escape, so the source reads as what it
holds:

```ocaml
"a \u{2192} b"            -- "a → b", which wand f writes as such
"\u{202E}"                -- RIGHT-TO-LEFT OVERRIDE, kept as the escape
```

The escapes are `\n`, `\t`, `\r`, `\\`, `\"`, `\%`, `\$`, `\#`, `\xNN` and
`\u{...}`. Any other is a lex error that lists them.

String concatenation with `++`, which also joins two lists
([Joining and `Concat`](#joining-and-concat)):

```ocaml
"foo" ++ "bar"           -- "foobar"
```

### Backtick strings

Between backticks each character is itself. There are no escapes. A quote
is a quote, and a backslash is a backslash. Use this form for text written in
another language:

```ocaml
`{"hello": "world"}`
`\d+\s*(\w+)`
`C:\Users\ada`
```

A backtick string spans lines, and the layout is the text. A newline
directly after the opening backtick is not part of it, so a literal can start
on the line below. wand trims nothing else. Indentation and the final newline
stay:

```ocaml
`
Hello World
This was a line break
`
```

is `"Hello World\nThis was a line break\n"`.

`%{...}` still interpolates, so a backtick string is a template like any
other:

```ocaml
let user = "ada"
`{"name": "%{user}", "role": "admin"}`
```

So `%{` is the one sequence a backtick string cannot hold as itself. An
interpolation can hold an ordinary string, and that string can escape the
percent, so `%{"\%{"}` writes `%{` and keeps the backtick string:

```ocaml
`let status = "%{"\%{"}dirty} changed"`   -- let status = "%{dirty} changed"
```

The other way is an ordinary string, with the percent escaped:
`"\%{literal}"`. [Primitives](#primitives) lists the same escape. If a `%{`
in a backtick string never closes, lexing fails, and the error names both.
Generated shell and template text usually fails this way.

A backtick string is an ordinary `String`. The syntax changes how you write
it, not what it is. It concatenates, interpolates and matches like any other
string:

```ocaml
`ab` ++ `c`                    -- "abc"

match answer with
| `yes` -> 1
| _     -> 0
```

### A `String` is bytes

There is no encoding layer. A `String` holds bytes, `String.length` counts
them, and nothing validates that they are UTF-8.

That is the right model for what wand does. It reads log files, shell
output, filenames and configuration, and all of those are bytes. A log with
one badly-encoded line is an ordinary thing to have to summarise, and a
`String` that validated UTF-8 would refuse to open the file. Paths are
byte-oriented for the same reason: the operating system takes bytes, and
inventing an encoding on the way through would break the one job the value
has.

Most of the module is correct on any input without knowing about encodings,
because a UTF-8 continuation byte can never be mistaken for an ASCII
character. Splitting on an ASCII delimiter is safe by construction:

```text
==  !=  <  >          split   lines   words   join
contains?   starts_with?   ends_with?   empty?
trim   trim_left   trim_right   repeat   replace (ASCII needles)
```

These read bytes where a reader might expect characters. The answers are
for `"café"`, which is five bytes and four characters:

| written | answers | reads |
|---|---|---|
| `String.length "café"` | `5` | bytes, not characters |
| `String.bytes "café"` | five strings | the é comes back as its two bytes |
| `String.upper "café"` | `"CAFé"` | ASCII only; the é is untouched |
| `String.slice 0 4 "café"` | `caf` and half the é | a cut can land inside a character |
| `String.reverse "café"` | mojibake | the é is reversed byte by byte |

`upper` and `lower` are the ones to watch, precisely because they *work* for
the ASCII cases that make up almost every use — a header name, an
environment variable, a command word. The failure only shows when user data
is case-folded, by which time the code has shipped and looks fine.

`Regex` matches bytes on the same terms. `.` is one byte:

```ocaml
Regex.match? r/^.$/ "é"      -- false
Regex.match? r/^..$/ "é"     -- true
```

Cutting text down for display is the case where that matters, and
`String.truncate` is the one function here that knows about UTF-8. It takes
at most n bytes and never ends inside a character:

```ocaml
String.slice 0 4 "café"       -- four bytes, the last one half of the é
String.truncate 4 "café"      -- "caf"
String.truncate 5 "café"      -- "café"
```

The budget is bytes, as every other `Int` in the module is, so
`String.length (String.truncate n s)` is never above `n`. It is not a
display width, for the reason below. Bytes that are not UTF-8 are cut at
`n`, because there is no character there to keep whole.

**`length` counts bytes and keeps the name on purpose.** The question people
reach for it with is a width or an alignment check, and a character count
would not answer that either: a CJK character occupies two terminal columns
and a combining mark occupies none. Display width is a third quantity.
Counting characters instead would swap one wrong answer for a different
wrong answer while implying the question had been settled.

The boundary is not a problem. `JSON`, `TOML` and `Decode` turn a document's
escapes into UTF-8 bytes, so text read from a manifest compares and matches
against a literal in the source:

```ocaml
let doc = JSON.parse! `{"who": "caf\u00e9"}`
JSON.decode (Decode.field "who" Decode.string) doc == Ok "café"    -- true
```

---

## Lexical domain types

wand has literal syntax for the values a script uses most. Each one is a
type of its own, not a string. So the type checker catches a `DateTime` that
you gave where a `Duration` belongs.

| Type | Example literals |
|---|---|
| `Path` | `/etc/hosts` `/home/user/file.txt` `./relative` |
| `Glob` | `*.wand` `.*.txt` `./**/*.ml` `**.wand` |
| `DateTime` | `2024-01-15T14:30:00Z` `2024-01-15T09:00:00+05:30` `2024-01-15` |
| `Duration` | `5min` `1h30m` `2d` `500ms` `1w` |
| `URL` | `https://example.com` `http://localhost:8080/api` |
| `IPv4` | `192.168.1.1` `10.0.0.1` |
| `CIDR` | `192.168.0.0/24` `10.0.0.0/8` |
| `Port` | `:80` `:8080` `:443` — 0 to 65535; outside that is a lex error naming the rule |
| `Version` | `1.2.3` `0.1.0` `1.2.3-alpha.1` |
| `Size` | `10MB` `512KB` `1.5GB` `100B` |

```ocaml
let deadline = 2024-12-31
let server   = https://api.example.com
let log_dir  = /var/log/app
let timeout  = 30s
let limit    = 100MB
```

### Reserved words

These words belong to the language, and a name cannot be one of them:

```
and  as  do  else  end  ensures  fn  for  fun  handle  if  implement
import  in  interface  let  match  or  requires  return  then  try  type
unless  when  with
```

Six of them do something other than start a form of their own:

| word | what it does |
|---|---|
| `fun` | an error: a function is written `fn`, and `wand t --fix` writes it |
| `when` | an error: a guard is written `if`, and `wand t --fix` writes it |
| `for`, `do` | an error that says wand has no loops, and names `List.each` and `List.map` |
| `or` | an error that names `\|\|` |
| `end` | an error that says expressions group with brackets, not `begin ... end` |

`return` names the arm of a `handle` that the body's own value reaches.

`true` and `false` are the two `Bool` values, and `_` is the wildcard. A
reserved word where a name goes is a parse error that names the word:

```ocaml
let type = 1
-- parse error: 'type' is a reserved word; use another name, such as `type_`
```

A field name is the exception: `c.type` and `Condition(type = "Ready")`
are allowed (see [A keyword names a field](#a-keyword-names-a-field)).

`result` is not reserved. It is an ordinary name, and only an `ensures`
clause gives it a meaning of its own (see [Contracts](#contracts)).

---

## Let bindings

```ocaml
let x = 42
let greeting = "hello"
```

With a type annotation:

```ocaml
let x : Int = 42
let name : String = "wand"
```

### Destructuring

The left side of a `let` is a pattern, so one `let` can take a value apart
and give a name to each part. Any pattern that a `match` arm takes is
correct here, with the same meaning:

```ocaml
let (code, body) = response              -- a tuple
let ((a, b), c) = ((1, 2), 3)            -- nested
let (_, status) = response               -- `_` keeps a part without a name
let [first, second] = pair_list          -- a list of exactly two
let [head :: rest] = lines               -- the first element, and the rest
let [a, b :: _] = args                   -- the first two of a longer list
let {host, port = p} = config            -- a map: `host` punned, `port` renamed
let Pod(name, restarts) = pod            -- named fields, punned
let Pod(name = n) = pod                  -- one field, renamed
let Wrap inner = wrapped                 -- a positional constructor
let Foo.Conf(port) = conf                -- a constructor written with its type
```

The same forms work at the top of a file, in a block and in a `let ... in`.
A parameter is a pattern too: [Destructuring arguments](#destructuring-arguments)
shows each form as a function's argument.

A pattern that does not match the value raises "pattern match failure"
during the run. The shape of a tuple or of a record is part of its type, so
those patterns always match. The rest can fail:

- A list pattern gives the length: `let [a, b] = xs` fails unless `xs` has
  exactly two elements, as `| [a, b] ->` does in a `match`. Write
  `[a, b :: _]` for the first two of a list that can be longer.
- A constructor of a type with more than one: `let Some x = o` fails when
  `o` is `None`.
- A map pattern names keys, and fails when a key is not in the map. It
  ignores the keys it does not name.

A function that destructures with a pattern that can fail can raise, so
`wand t` asks for a `!` in its name (V-BANG1). When the value can have
more than one shape, use `match`, which says what to do with each. A
constructor with no fields needs brackets at the top of a file,
`let (None) = x`, because `let None = x` gives the name `None` to a value.

---

## Functions

```ocaml
let double x = x * 2
let add x y  = x + y
```

Anonymous functions with `fn`:

```ocaml
fn x -> x + 1
fn x -> fn y -> x + y
```

Recursive functions reference themselves by name:

```ocaml
let fact n = if n <= 0 then 1 else n * fact (n - 1)
```

With a return type annotation:

```ocaml
let double x : Int = x * 2
```

Multi-equation functions — pattern match directly in the definition:

```ocaml
let fib 0 = 0
let fib 1 = 1
let fib n = fib (n - 1) + fib (n - 2)
```

The equations are one definition. Write them on consecutive lines. Give
each one the same number of parameters. wand tries them in the order you wrote
them. If an earlier equation already covers a later one, that is an error:

```ocaml
let f _ = 0
let f 1 = 1     -- error: equation 'f 1' is unreachable
```

Together, the equations must also cover every case. wand checks this as it
checks a `match`.

A file declares definitions. The REPL edits them. So neither check applies
in the REPL. A second `let` for a function that exists adds a clause to it,
and the REPL reports `f : Int -> Int, 2 equations`. The merged function tries
specific patterns before catch-alls, whatever order you entered them in. A
base case that you add after a catch-all still fires. If two clauses have the
same pattern, the newer one wins. The REPL also accepts equations that do not
yet cover every case. The gap shows as `{Raise}` in the reported type, and a
call that lands in the gap raises a pattern-match failure.

Works locally too, with `in` — repeating `let` on each equation or not:

```ocaml
let answer =
  let fib 0 = 0
  let fib 1 = 1
  let fib n = fib (n - 1) + fib (n - 2)
  in fib 10

let answer =
  let fib 0 = 0
  fib 1 = 1
  fib n = fib (n - 1) + fib (n - 2)
  in fib 10
```

The second form works only in a local definition. At the top level each
equation needs its own `let`, because there is no `in` to end the
definition.

In the second form, a line that starts with the name is an equation only
if its arguments are patterns and an `=` follows them. Otherwise it is a
call: below `let log x = ...`, the line `log (String.upper x)` calls `log`.

Mutually-recursive functions — chain definitions with `and`:

```ocaml
let is_even n = if n == 0 then true else is_odd (n - 1)
and is_odd n = if n == 0 then false else is_even (n - 1)
```

Works the same way locally, with `in`:

```ocaml
let answer =
  let is_even n = if n == 0 then true else is_odd (n - 1)
  and is_odd n = if n == 0 then false else is_even (n - 1)
  in is_even 7
```

In the REPL, enter a group as one entry. The first line alone does not
typecheck, because its partner is unbound. So put the `and` at the end of the
line. Do not start the next line with it:

```text
>> let is_even n = if n == 0 then true else is_odd (n - 1) and
   .. is_odd n = if n == 0 then false else is_even (n - 1)
   ..
is_even : Int -> Bool
is_odd : Int -> Bool
```

A blank line ends the group. In a file the `and` can sit at either end of
the line break, because you see the whole definition at once.

Each member of an `and` group must be a function with at least one
parameter. wand evaluates eagerly, so a plain value cannot use a sibling that
does not exist yet. Only the body of a function waits for a call.

### Destructuring arguments

A parameter is a pattern, as the left side of a `let` is. So a function can
take its argument apart where it names it, with no `let` or `match` in the
body. Each form that [Destructuring](#destructuring) shows is correct here:

```ocaml
type Pod(name: String, restarts: Int)
type Amount = Bytes Int

let describe Pod(name, restarts) = "%{name}: %{restarts}"   -- named fields
let restarted? Pod(restarts = n) = n > 0                    -- one field, renamed
let bytes (Bytes n) = n                                     -- a positional payload
let swap (a, b) = (b, a)                                    -- a tuple
let add_pair n (a, b) = n + a + b                           -- after a plain parameter
let endpoint! {host, port} = "%{host}:%{port}"              -- a map
let first_two! [a, b :: _] = (a, b)                         -- a list

List.map (fn Pod(name) -> name) pods                        -- in a `fn`
Map.to_list counts |> List.map (fn (k, v) -> "%{k}=%{v}")
```

Most patterns need no brackets of their own here. A tuple, a list and a map
have brackets already, and a field list stands against its name. Two forms
need them:

- A positional payload. Parameters are separated by spaces, so
  `let bytes Bytes n = n` is a function of two parameters, `Bytes` and `n`.
  Write `let bytes (Bytes n) = n`, as in OCaml.
- A constructor written with its type: `fn (Foo.Pod(name)) -> name`. A `.`
  ends the parameters.

A tuple and a record always match, because their shape is part of the type.
The other patterns can fail: a list of the wrong length, a map without the
key, a constructor of a type with more than one. A function with such a
parameter can raise, so `wand t` asks for a `!` in its name (V-BANG1). To
cover each case, write one equation for each, as
[multi-equation functions](#functions) do:

```ocaml
type Shape = Circle Int | Rect Int Int

let area (Circle r) = 3 * r * r
let area (Rect w h) = w * h

let sum [] = 0
let sum [h :: t] = h + sum t
```

### A call in tail position

A call is in tail position when its value is the value of the body around
it. That is the last statement of a block, either branch of an `if`, the
body of a match arm, and the body of a `let ... in`.

A tail call does not grow the stack, so a loop written as one runs to any
depth:

```ocaml
let sum 0 acc = acc
let sum n acc = sum (n - 1) (acc + n)     -- tail: nothing waits on it

sum 10000000 0
```

A call that is not in tail position leaves work behind it, so it keeps a
frame per level and its depth is bounded by memory:

```ocaml
let sum 0 = 0
let sum n = n + sum (n - 1)               -- not tail: the `+` waits
```

Both compute the same answer. The first is the one to write for a list or a
count that is not small.

---

## If expressions

```ocaml
if x > 0 then "positive" else "non-positive"
```

An `if` with nothing to do when the condition is false leaves the branch out:

```ocaml
if stashes > 0 then IO.println "Stashes: %{stashes} saved"
```

This is the same expression as `else ()`. It is not a second kind of
conditional. The branch must be `Unit`, because a branch that is not there can
only be `()`:

```ocaml
if ready then 1
-- an `if` with no `else` does nothing when the condition is false,
--   so its branch must be Unit -- this one is Int
```

`wand f` removes an empty `else`: `if c then f () else ()` comes back as
`if c then f ()`.

A branch that starts on a line of its own holds one statement for each line,
as the body of a definition does (see [Sequencing](#sequencing)). The branch
ends at the `else`, and at a line that falls back to the column of the `if`
or to its left:

```ocaml
if !(Regex.match? num n) then
  IO.println_err "N must be a whole number of 0 or more"
  Proc.exit 2
else
  let count = Int.of_string! n
  IO.println "counting to %{count}"
  count
```

A branch that starts on the `then` or `else` line is one statement, and the
lines under it continue that statement. `wand f` writes a branch of several
statements as one bracketed sequence, `then (IO.println_err "..."; Proc.exit 2)`.

### `unless`

`unless` is `if` with the condition the other way. The `then` branch runs
when the condition is false:

```ocaml
unless FS.exists? src then Proc.exit 2
unless n > 100 then "small" else "big"
```

All the rules of `if` apply. An `unless` with no `else` does nothing when
the condition is true, so its branch must be `Unit`. Use it where the
alternative is `if !(...)`: a reader can miss a `!`, but not a word.

A `match` that has only the arms `true` and `false` is an `if` written
longer. `A-IF1` reports one, and says whether `if` or `unless` fits.

---

## Pipeline

The pipeline operator `|>` has two meanings. The shape of the right operand
decides which one. This is the only operator in wand decided by what is
written rather than by what it answers with. To know which meaning applies,
read the right side. You never need a value from the run.

**Form 1 — application.** When the right operand is any ordinary expression,
`x |> f` is exactly `f x`:

```ocaml
[1, 2, 3] |> List.map double |> List.filter (fn x -> x > 2)
$(git log --oneline) |> String.lines |> List.length
```

**Form 2 — stdin threading.** The right operand is literally a `$()` or a
`$?()` form. Then `|>` sends the left value, a `String`, to the standard input
of the command:

```ocaml
$(git log --oneline) |> $(grep "fix") |> $(wc -l)
report |> $?(mail -s "nightly" ops@example.com)
```

The stdout of each stage becomes the stdin of the next stage. `|>`
associates to the left, so a chain reads like a shell pipeline. A `$?()` stage
gives a `ShellResult`, so it ends the chain. To continue, pipe its `.stdout`
yourself.

**The difference is syntactic, and that is the point.** `$()` is not a
function value. `let g = $(grep foo)` runs `grep` immediately and binds its
output. It does not make a stage that you can pipe into. wand sends stdin only
when `$()` or `$?()` comes directly after `|>`. You can decide the meaning from
the text, with no type information: if the right side starts with `$`, wand
runs a process; if it does not, wand applies a function.

**Choosing between wand pipes and shell pipes.** Both of these are idiomatic:

```ocaml
$(git log --oneline | grep fix | wc -l)          -- one shell pipeline
$(git log --oneline) |> $(grep fix) |> $(wc -l)  -- three wand stages
```

Use a **shell pipe** in three cases: you copy an existing one-liner, the
pipeline is one idiom, or only the last output matters. wand sees one
operation. Use **wand stages** in three cases: you want a typed function
between two commands, you want `$?()` to handle the failure of one stage, or
you want to see each stage. Put the boundary where you want types, errors or
an audit trail to start.

---

## Sequencing

Expressions evaluated for their effects are separated with `;`; the value of
the sequence is the last expression:

```ocaml
IO.println "starting";
IO.println "working";
42
```

A newline alone ends a statement. So at the top level of a file you need `;`
in two cases only: to put several statements on one line, or to make the
sequence explicit.

A newline does not end a statement if the next line is indented past the
statement it follows. That line continues it:

```ocaml
let names =
  List.filter
    short?
    everyone
```

Indentation is the whole of the rule. A line back at the statement's own
column starts a new statement; a line further in continues the one above.
A file indented consistently is a layout choice, not one long expression.

A newline does not end a statement if the next line starts with an operator
either. A pipeline that leads with `|>` needs this:

```ocaml
let count =
  names
  |> List.filter short?
  |> List.length
```

`-` follows the same rule, and there it can surprise you. These two lines
are one statement, and `a` is `-1`:

```ocaml
let a = 1
-2
```

Write `let b = -2` if you want a second statement.

A newline ends a binding inside a block, exactly as it does at the top
level:

```ocaml
let deploy! target = (
  let config = Path.of_string "%{target}/config.toml"
  FS.write_file! config "version = \"1\"\n"
)
```

`;` still works, and so does `in`. All three say the same thing, and `wand f`
writes one of them: the `;` of the block the binding is in, and `in` where
there is no block. So the newline is a way to write a binding, not a third
form to read.

A body that starts on a line of its own holds one statement for each line.
This is true for the body of a definition, of a `fn`, of a `match` or
`handle` arm, and for a `then` or `else` branch (see
[If expressions](#if-expressions)). The lines run one after the other, and
the body's value is the value of the last one:

```ocaml
match found with
| Some n ->
  IO.println "found %{n}"
  n
| None -> 0
```

A `;` at the end of a line says the same as the newline, so a body written
with one after each statement runs the same way:

```ocaml
let report n =
  IO.println "found %{n}";
  n
```

This is also true for a body inside a block. In an arm of a `match` in
`( ... )`, a `;` at the end of a line continues the arm while the line below
is at or past the arm body's column. A line at the block's own column is the
next statement of the block:

```ocaml
let show x = (
  match x with
  | None -> ()
  | Some v ->
    let next = v * 2;
    IO.println "%{next}"
)
```

`wand f` writes these lines as one bracketed sequence,
`(IO.println "found %{n}"; n)`. A body that starts on the `=` or `->` line is
one statement, and the lines under it continue that statement. A line after a
`;` that falls back inside the body's column is not part of the body, and
wand reports it, since the `;` there ended the definition.

An arm that starts its own line is the exception: a `;` on the arm's line
joins the statement after it, on that line, to the arm. The arm's value is
the last of them:

```ocaml
match Int.of_string text with
| Ok n -> n
| Error why -> IO.println_err why; 0
```

`0` is the value of the `Error` arm, and `wand f` writes the arm as
`| Error why -> (IO.println_err why; 0)`. A `match` written on one line, as
`let f b = match b with | true -> 1 | false -> 0; f true`, gives its `;` to
the binding, which ends there. So does a `;` at the end of an arm's line.

A `;` at the start of a line says the same as one at the end of the line
above. This includes a `;` on a line of its own after a binding whose value
ends on a `match` or `handle` arm. The `;` is to the left of the arms, so no
arm can hold it, and it ends the value as `in` does:

```ocaml
let next text =
  let t = match Int.of_string text with
    | Ok n -> n
    | Error _ -> 0
  ;
  t + 1
```

`wand f` writes that `;` as `in`. The `;` must be at or past the binding's
column. A `;` at the column of the definition itself still ends the
definition, as it does at the top level of a file.

Inside a bracket that a statement opened, a newline is formatting again and
an application continues across it. That is what lets an argument list run
down the page:

```ocaml
let deploy! target = (
  FS.mkdir! (Path.of_string target);
  FS.write_file! (Path.of_string "%{target}/config.toml") "version = \"1\"\n";
  "deployed"
)
```

The `;` form, spelled out:

```ocaml
let deploy! target = (
  FS.mkdir! (Path.of_string target);
  FS.write_file! (Path.of_string "%{target}/config.toml") "version = \"1\"\n";
  "deployed"
)
```

The value of the sequence is the last expression. A `;` before the `)` is
allowed. wand discards each statement before the last one. So `V-DROP1` reports
a discarded `Result` here, as it does for a top-level statement. Match it, call
the `!` sibling, or bind it to `_` to say that the failure does not matter.

### A binding in a block

A `let` in a block binds for the rest of that block:

```ocaml
let deploy! release work = (
  let stage = Path.join work (Path.of_string "pkg");
  let archive = Path.of_string "./dist/%{release}.tar.gz";
  FS.mkdir! stage;
  FS.copy! archive stage;
  "deployed"
)
```

`;` ends the binding's right-hand side, exactly as a newline does at the top
level of a file. So a block and a file read the same way, and naming two
values costs no indentation.

A function body needs no brackets for this. A `;` after a binding ends its
right-hand side there too, and what follows — indented to the binding's own
column — is the body:

```ocaml
let of_hex algorithm text =
  let want = _hex_length algorithm;
  let lower = String.lower text;
  String.length lower == want
```

That is the newline's rule, written with a `;`: both end the value and hand
the rest to the body. A line that falls back inside the binding's column is
not its body, and there the `;` ends the statement as before.

Sequencing two statements that bind nothing still wants the brackets, for
the same reason a newline does not join them: `f (); g ()` on two lines is
an application, not a sequence.

A block cannot end with a binding. Nothing would read the name, so it is a
parse error:

```ocaml
(f (); let x = 1)
-- parse error: this binding has no body: a block cannot end with a `let`,
--   because nothing would read the name
```

`let ... in` gives the name to the rest of the body, as in OCaml, Haskell
and F#: a `;` after the expression does not stop it. In
`(let x = 1 in x + 1; x)` both `x`s are the `1`. Brackets narrow a name:
in `((let x = 1 in x + 1); 9)` the `x` belongs to `x + 1` and to nothing
else.

`let () = e1 in e2` still works and means the same thing. It also guarantees
that `e1` is `Unit`.

`in`, the block's `;`, and the newline that ends a right-hand side all bind
the name over the same body, so they are one thing to the compiler. `wand f`
writes the `;`, and a function written any of the three ways comes back the
same way:

```ocaml
let of_hex algorithm text =
  let want = _hex_length algorithm;
  let lower = String.lower text;
  String.length lower == want
```

One spelling survives that, and it says something the `;` cannot.

`in` stays where the value ends on a `match` or `handle` arm. An arm runs to
the next `|`, so a `;` sitting on one is read as part of it; `in` is a keyword
no arm can swallow, and it needs no brackets to hold the two apart:

```ocaml
let release =
  fn taken -> match taken with
    | Ok taken -> fs_unlock taken
    | Error _ -> ()
in
Resource.make acquire release
```

Here too `in` gives the name to the rest of the body, however many
statements follow it.

The brackets stay where the statements are not all bindings. A `;` ends a
binding's right-hand side and hands the rest to its body, and that is the
whole of what it does outside brackets — a statement that binds nothing is
not joined to what follows by a `;` any more than by a newline, so a block
holding one keeps the brackets that make it a block.

---

## Pattern matching

```ocaml
match x with
| 0 -> "zero"
| 1 -> "one"
| n -> "other: %{n}"
```

With guards:

```ocaml
match n with
| x if x < 0  -> "negative"
| x if x == 0 -> "zero"
| _           -> "positive"
```

A guard starts with `if` after the pattern. A pattern never holds `if`, so an
`if` before the `->` always starts a guard. An `if` after the `->` starts the
arm's body, as in `| x -> if x > 0 then "up" else "down"`. A guard that is
itself an `if` expression goes in brackets:
`| x if (if strict then x > 0 else x >= 0) -> ...`.

`when` is the earlier spelling of a guard. It is an error that names `if`,
and `wand t --fix` writes `if`.

A constructor whose payload is the unit matches `()`, as the unit does
alone:

```ocaml
match FS.write_file /tmp/x "1" with
| Ok () -> "written"
| Error e -> e
```

### Several patterns in one arm

An arm can give more than one pattern, each after a `|`. The arm matches when
one of its patterns matches, and wand tries them in the order you write them:

```ocaml
match part with
| Some "major" | Some "minor" | Some "patch" -> bump part
| _ -> usage ()
```

An arm ends at its `->`. So a `|` before the `->` gives one more pattern to
the same arm, on the same line or on the line below:

```ocaml
match code with
| 0 -> "ok"
| 1
| 2 -> "warning"
| _ -> "error"
```

Each pattern of an arm must bind the same names, with the same types. The
body uses those names, and it must find them whichever pattern matched. If a
name is missing, or it has two types, that is a type error that names it:

```ocaml
match r with
| Ok n | Error n -> n            -- correct when both sides are the same type
| Ok n | Error e -> n            -- type error: `Ok n` binds 'n' and `Error e` does not
```

A guard applies to the whole arm, whichever pattern matched:
`| Ok n | Error n if n > 0 -> ...`.

Inside another pattern, put the patterns in brackets:

```ocaml
match x with
| Some (1 | 2) -> "small"
| Some _ -> "large"
| None -> "none"
```

The exhaustiveness check reads each pattern of an arm separately. A pattern
that the arms above it, or the patterns before it in the same arm, already
match can never run the arm. `wand t` reports it as `V-ARM1`:

```ocaml
match x with
| Some _ -> 1
| Some 1 | None -> 0             -- V-ARM1: `Some 1` matches nothing new
```

`wand f` writes the patterns of an arm on one line when they fit, and one
on each line, each with its `|`, when they do not.

### A match inside an arm

A `match` in an arm needs no parentheses. Its arms are the lines level with
its first arm. An arm that starts a line to the left of the first arm ends
the inner match, and belongs to the match outside it:

```ocaml
match args with
| [n] ->
  match Int.of_string n with
  | Ok x -> x
  | Error _ -> 0
| _ -> 1
```

Here `| _ -> 1` is an arm of `match args`, so `[]` gives `1`. The first arm
sets the column, not the `match` keyword, so a `match` at the end of a line
reads the same way:

```ocaml
match args with
| [n] -> match Int.of_string n with
  | Ok x -> x
  | Error _ -> 0
| _ -> 1
```

If the inner match has its first arm on the `with` line, an arm on a line
below that is level with the outer arms belongs to the outer match. The
same rule applies to the arms of a `handle`.

Columns cannot separate arms that are on one line. In
`match p with | (a, b) -> match a with | true -> 1 | _ -> 2`, all arms
after the inner `with` are arms of the inner match. Put the inner match in
parentheses to stop it before the end of the line. `wand f` writes each
nested match in parentheses, on its own lines:

```ocaml
match args with
| [n] -> (
  match Int.of_string n with
  | Ok x -> x
  | Error _ -> 0
)
| _ -> 1
```

### Exhaustiveness checking

`wand t` checks that each `match` covers every case. A case that is missing
is a type error, not a surprise during a run:

```ocaml
let f x = match x with | 0 -> "zero"
-- wand t: type error: non-exhaustive match: missing case, e.g. _ -- add an arm for it: | _ -> ...
```

For a list, the message names the shape that no arm matches, and gives the
arm as you write it:

```ocaml
let g xs = match xs with | [x] -> x
-- wand t: type error: non-exhaustive match: no arm matches the empty list
--   -- add an arm for it: | [] -> ..., or | _ -> ... for every list the arms leave out
```

`[x]` matches a list of exactly one element. A match on a list needs an arm
for `[]`, or a last `| _ ->` arm. A list that is too long has its arm
written in the same form:

```ocaml
let h xs = match xs with | [] -> 0 | [x] -> x
-- wand t: type error: non-exhaustive match: no arm matches a list of two or
--   more elements -- add an arm for it: | [_ :: _ :: _] -> ..., or | _ -> ...
--   for every list the arms leave out
```

A guard (`if`) can fail to fire, so a guarded case never covers anything
by itself. It always needs a plain case beside it.

Some types hold too many values to list: `Int`, `Float`, `String` and the
other lexical domain types. Only a wildcard or a variable pattern covers one
of these. wand checks the rest against their constructors: `Bool`, tuples,
lists, `Result`, and the variant types you define, which include generic ones
like `Option`.

A map pattern is partial by design. wand never reports one.

---

## Tuples

```ocaml
let pair   = (1, 2)
let triple = (true, "hello", 42)

let (a, b) = pair      -- destructure

pair.0                 -- 1: the element at position 0
triple.2               -- 42
```

`p.N` reads the element of a tuple at position `N`. `p.0` is the first
element. A tuple of three has `.0`, `.1` and `.2`. The type of the tuple
gives its size, so an index past the end is a type error:

```ocaml
(1, 2, 3).3
-- type error: a tuple of 3 has elements .0 to .2
```

The digits after a `.` are one index. `p.0.1` reads `.1` of `p.0`, and is
never `p` and the `Float` `0.1`:

```ocaml
let nested = ((1, 2), 3)
nested.0.1             -- 2
```

An index has no leading zero. `p.01` is a lex error that says to write
`p.1`.

The type of the tuple must be known by the end of the file, not at the
read itself. An argument written after a
lambda gives it its type, so `List.filter (fn p -> p.1 > 0) pairs` is
accepted, and so is a lambda given straight to a fold with its initial
value. A function can also give the type itself, as this fold step does in
its `else` branch:

```ocaml
let step acc line = if line == "" then acc else (acc.0 + 1, acc.1)
List.fold_left step (0, 0) ["a", "", "b"]   -- (2, 0)
```

When the definition does not give the type, a use further down the file
gives it. Until then the definition is not generic in that type, so it has
one type in the file: the first use gives it, and a use with a different
tuple is a type error.

```ocaml
let render e = "%{e.1} %{e.0}"
render ("a", 1)        -- "1 a"
render (1, "a")
-- type error: expected String, got Int
```

A parameter that nothing in the file gives a type needs its type written.
The error is at the read:

```ocaml
let second p = p.1
-- type error: 'p' needs its type before '.1' can be read: write its tuple
-- type, such as '(p: (A, B))'

let second (p: (String, Int)) = p.1
```

`wand f` keeps `p.1` as it is written.

---

## Lists

```ocaml
let xs    = [1, 2, 3]
let empty = []

1 :: [2, 3]            -- cons: [1, 2, 3]
1 :: 2 :: 3 :: []      -- [1, 2, 3]
```

A list has no `xs[1]` index. An element is read with `List.get`, which
gives an `Option`, or with `List.get!`, which raises. `xs[1]` is a type error
that names the two:

```ocaml
xs[1]
-- type error: use List.get 1 xs (as an Option) or List.get! 1 xs

List.get 1 xs          -- Some(2)
List.get! 1 xs         -- 2
```

List patterns:

```ocaml
match xs with
| []        -> "empty"
| [x]       -> "one element: %{x}"
| [x, y]    -> "exactly two"
| [h :: t]  -> "head %{h}, tail %{t}"
```

Cons patterns chain, matching several leading elements at once:

```ocaml
match xs with
| [a :: b :: c :: t] -> "first three: %{a}, %{b}, %{c}, rest: %{t}"
| _                  -> "fewer than three elements"
```

The leading elements can also be written with commas, before one `::` and
the tail: `[a, b, c :: t]` is the same pattern as `[a :: b :: c :: t]`, and
`wand f` writes it that way. This is a pattern form only. In an expression,
`[1, 2 :: t]` is a list whose last element is `2 :: t`.

Cons is `::`, never a single `:`. A `:` gives a name a type, so `[h : t]` and
`(h : t)` are parse errors, and `wand t --fix` changes each `:` to `::`.

The same patterns work in a `let`, with the same meaning. A list pattern
gives the length, so a `[_ :: _]` tail takes the rest of a longer list:

```ocaml
let xs = [1, 2, 3]

let [a, b, c]   = xs    -- a = 1, b = 2, c = 3
let [a, b :: _] = xs    -- a = 1, b = 2
let [h :: t]    = xs    -- h = 1, t = [2, 3]
```

The shape of a tuple is part of its type. So a wrong pattern for a tuple is
a type error. The length of a list is not part of its type. So a `let` that
names a different number of elements than the list holds is accepted, and it
fails during the run:

```ocaml
let [a, b] = [1]
-- runtime error: pattern match failure
let [a, b] = [1, 2, 3]
-- runtime error: pattern match failure
```

Use `match` when the length is not known. [Destructuring](#destructuring)
has every pattern a `let` takes.

Multi-equation over lists:

```ocaml
let sum []      = 0
let sum [h :: t] = h + sum t
```

---

## Maps

String-keyed, homogeneous maps. The type is `Map T` where `T` is the value type.

```ocaml
let m = {x = 1, y = 2, z = 3}   -- Map Int
```

A key is any string. Put quotes around a key that is not an identifier.
Most keys in a document from elsewhere need them:

```ocaml
{"content-type" = "application/json", "@type" = "Pod", name = "web"}
```

Quoted keys work in patterns too: `| {"content-type" = v} -> v`.

A name alone puns, as it does in a map pattern: `{name, port}` is
`{name = name, port = port}`, and `{name, port = 80}` mixes the two forms.
`wand f` writes `{name = name}` as `{name}`. A quoted key always carries its
value.

Every value in a map has the same type. Values of different types under
names are a record, and a record needs a `type`. The type error says so and
writes the type with the map's own names:

```ocaml
{groups = Map.empty, skipped}
-- type error: expected Map 'a, got Int. `{...}` builds a Map, and all its
-- values have one type. Named fields of different types need a type:
-- `type T(groups: ..., skipped: ...)`, then `T(groups = ..., skipped)`

type Acc(groups: Map (List Int), skipped: Int)
Acc(groups = Map.empty, skipped)
```

A map holds a key once. Give a key twice, and the last value wins. The key
keeps the position where it first appeared. That is what an assignment means.
It also writes a document back in the order it arrived:

```ocaml
{a = 1, b = 2, a = 9}        -- {a = 9, b = 2}
Map.set "b" 99 {a = 1, b = 2, c = 3}   -- {a = 1, b = 99, c = 3}
Map.merge {a = 1, b = 2} {b = 9}       -- {a = 1, b = 9}
```

The order is how a map prints and writes, not what it holds. Two maps are
equal when they have the same keys and an equal value under each, whatever
order the keys arrived in:

```ocaml
{a = 1, b = 2} == {b = 2, a = 1}       -- true
```

A JSON document can name a key twice, but a `Map` cannot hold one twice.
Each reader takes the later value: `JSON.field`, `Decode.field`, and the `Map`
from `JSON.get_object`. So two readers of one document always agree.

Using the `Map` module:

```ocaml
Map.get  "x" m     -- Some(1)
Map.get! "x" m     -- 1  (raises on missing)
Map.has? "x" m     -- true
Map.set  "w" 4 m   -- {w = 4, x = 1, y = 2, z = 3}
Map.delete "x" m   -- {y = 2, z = 3}
Map.keys   m       -- ["x", "y", "z"]
Map.values m       -- [1, 2, 3]
Map.size   m       -- 3
Map.empty? m       -- false
Map.to_list m      -- [("x", 1), ("y", 2), ("z", 3)]
Map.of_list [("a", 1), ("b", 2)]   -- {a = 1, b = 2}
Map.map    (fn x -> x * 2) m         -- {x = 2, y = 4, z = 6}
Map.filter (fn x -> x > 1) m        -- {y = 2, z = 3}
Map.merge m1 m2                      -- keys in m2 take precedence
```

A map pattern is partial. Name only the keys you need. A bare identifier is
short for the key and a variable of the same name. `key = pat` matches a
subpattern, or gives the value another name. A quoted key always takes that
form, because it has no identifier to shorten:

```ocaml
match m with
| {x, y} -> x + y            -- binds x and y by name
| {x = a, y = b} -> a + b    -- the rename form

let {x} = m in x             -- extract just x; other keys ignored
```

A key that the map does not hold fails during the run. A list of the wrong
length fails the same way. The keys of a map are not part of its type.

An empty map is `Map.empty`, and `{}` is the same value written as a
literal.

Brackets mean lists and nothing else. `[x = 1]` and `[x = a]` are refused,
and the error names the brace spelling.

---

## Shell execution

Run a shell command and get its stdout as a `String`. Raises on non-zero exit.

```ocaml
$(git status)
$(ls -la)
$(git log --oneline -%{count})      -- values go in with %{...}
```

Get full output without raising using `$?()`, which returns a `ShellResult`:

```ocaml
let r = $?(git status)
r.stdout   -- String
r.stderr   -- String
r.code     -- Int
```

### A command as a value: `$*(...)`

`$*(cmd)` is the command itself. Nothing runs:

```ocaml
let db     = "orders"
let backup = $*(pg_dump -Fc %{db})      -- Command. Nothing has run.

let out = Shell.run!   backup           -- String, raises on non-zero
let r   = Shell.query  backup           -- ShellResult
```

`$()` and `$?()` are this form run:

```ocaml
$(cmd)   is  Shell.run!  $*(cmd)
$?(cmd)  is  Shell.query $*(cmd)
```

Write the short form for a command you run where you write it, which is
almost always. Write `$*(...)` for one that is named, passed to a function,
or held in a list — which the short forms cannot express, since their
command is their text:

```ocaml
List.map Shell.query [$*(git fsck), $*(git gc --dry-run)]
```

**There is no function from a `String` to a `Command`.** That is what makes
`Shell.run!` safe. `%{...}` quotes a value as one argument inside a command;
inside a string it splices text. So `"echo %{name}"` is a `String` holding
whatever `name` says, and handing that to a shell would run it, where
`$(echo %{name})` passes it as one argument. The quoting lives in the
syntax, so a `Command` can only be built where its words were written.

A `Command` cannot go into another command. `%{c}` or `%!{c}` with a
`Command` is a type error, also as a list element. To use what the command
prints, run it with `Shell.run!` and splice the `String`. To run both, write
them in one `$(...)`.

#### Running a command in another directory

A command runs in the current directory of the process: the directory
that `wand` was started from, not the directory that holds the script. A
relative path in `FS` is read from the same directory. `Shell.in_dir dir c` is the
command `c`, to run in `dir`. It runs nothing. Give the result to any
function that takes a `Command`:

```ocaml
Shell.run! (Shell.in_dir build $*(make test))
json |> Shell.inspect_with! (Shell.in_dir repo $*(kubectl apply -f -))
$*(wand widget.wand) |> Shell.in_dir copy |> Shell.run!
```

Only that command runs in `dir`. The script and its other commands stay
where they are, because wand has no `cd`. A relative `dir` is read from the
current directory of the process. On a command that has a directory already, a relative
`dir` is read from that directory, as a second `cd` is. `CDPATH` plays no
part, and `-` is a directory named `-`, not `$OLDPWD`. A `dir` that is not
a directory raises when the command runs.

This is the way to write `sh -c 'cd dir && cmd'`. The manifest names the
command's own words, such as `Shell(make)`, and not `sh`, so `wand t`
checks each word. `--dry-run` shows the directory: `would run: make test
(in build)`. A mock sees only the command's words.

**Building one performs `Shell`.** A `Command` is where the words are, so it
is where the manifest answers for them: a file that writes `$*(git ...)` and
never runs it still declares `Shell` — narrowed to `Shell(git)` — and
`wand t` says so. `Shell` is the one label that means *does or describes*.
A handler intercepts the making of one as `Shell!command`.

```ocaml
let backup_cmd db = $*(pg_dump -Fc %{db})     -- Command ! {Shell}
```

A `Command` shows as it was written, with its interpolations resolved:
`$*(pg_dump -Fc orders)`.

### Interpolation: `%{...}` quotes, `%!{...}` splices

A command line is a sequence of arguments. A value that goes into one must
say which argument it is. There are two forms.

**Quote interpolate — `%{x}`.** The value becomes one argument, whatever it
holds. A space does not split it. `*` does not expand. `;`, `|`, a backtick
and `$(...)` are text:

```ocaml
let f = "two words.txt"
$(ls %{f})                  -- runs: ls 'two words.txt'

let p = "*.txt"
$(ls %{p})                  -- runs: ls '*.txt'        (one literal argument)

let n = "x; rm -rf /tmp/z"
$(echo %{n})                -- runs: echo 'x; rm -rf /tmp/z'
```

One byte a value cannot carry is NUL. A command line ends an argument at
one, so the whole spawn is refused — by the kernel, not by wand. A String
holds bytes and a NUL reaches one from a command's output, a file read or
`Base64.decode!`, so wand checks before it spawns and raises, which `try`
catches. The byte is rejected, never dropped: nothing runs with the value
cut short.

A command line also has a length limit (`getconf ARG_MAX`; on Linux, 128KB
for one argument too). A command that is longer is refused by the kernel,
and wand raises, which `try` catches. Give a large value on stdin with
`|>`, or in a file.

**One argument is not one that the command reads as data.** `%{x}` decides
where the argument ends. It does not decide how the command reads it, and a
value that begins with `-` is read as an option by most of them:

```ocaml
let pat = "--version"
$?(grep %{pat} notes.txt)   -- runs: grep '--version' notes.txt
                            -- which prints grep's version and matches nothing
```

The quoting is right — `--version` arrived as exactly one argument. It is
`grep` that reads a leading dash as a flag. A `String` value can start with
`-`, so where the value comes from outside the script, put `--` before the
operands when the command accepts it: `$(grep -- %{pat} notes.txt)`.

A `Path` has one correct form for this, and wand writes it: a `Path` whose
text starts with `-` goes in with `./` in front. It names the same file, and
no command reads it as an option. This applies where the value starts a
word, also between your own quotes, and to each `Path` element of a list.
After other text in the same word, as in `backup-%{p}` or `--out=%{p}`, a
command cannot read the value as an option, so it goes in as it is. A
`Path` that is absolute or starts with `./` already does not change:

```ocaml
let p = Path.of_string "-rf"
$(rm %{p})                  -- runs: rm './-rf'
```

Write `%{x}` between quotes of your own, and it becomes part of that word.
It is not an argument of its own. wand quotes it for the quote it sits in.
Between double quotes, wand closes your quote, puts the value in single
quotes and opens your quote again, so the word stays one word. A backslash
before each special character is not safe in every locale: in Big5 or GBK a
byte of the value and the backslash after it can be one character. The
shell reads nothing in the value as syntax:

```ocaml
let name = "$(whoami)"
$(echo "hi %{name}")        -- runs: echo "hi "'$(whoami)'""    (one argument)
$(grep "^%{name}" log)      -- the value is part of the pattern
```

wand reads the command far enough to know the context each `%{x}` lands in,
through every layer the shell reads through: a `%{x}` inside `"$(...)"`
is quoted for the substitution it sits in, not for the outer quotes.

Two contexts take the value as a number rather than a string. In
arithmetic — `$(( %{n} + 1 ))` — the value must be an `Int`, and it goes in
as its digits:

```ocaml
let n = 5
$(echo $(( %{n} + 1 )))     -- runs: echo 6   (n must be an Int)
```

Three contexts cannot carry a value safely, and a `%{x}` written in one is
an error that says so: inside backticks (use `$(...)`, where the value is
one argument), inside a `$'...'` string, and inside a heredoc body (pipe the
value in with `|>` instead). `[[ ... ]]` and `(( ... ))` read a word as a
number the same way `$(( ))` does; a file that narrows `Shell(...)` cannot
use `[[`, since no word list can bound what it evaluates.

bash also reads some operands again as arithmetic after they are quoted,
and arithmetic runs a `$(...)` in a subscript: a value `a[$(cmd)]` runs
`cmd`. So a `%{x}` must be an `Int` where it is an operand of `-eq`, `-ne`,
`-lt`, `-le`, `-gt` or `-ge` in `[[ ... ]]`, or an argument of `let`,
`declare`, `typeset` or `local`. In `[[ ... ]]`, a `%{x}` must be an
operand of a comparison or a test (`==`, `!=`, `=~`, `-n`, `-f` and the
others); after `-v`, inside `( )`, or alone, it is an error. A `%{x}` is
also an error as an argument of `unset`. `test` and `[ ]` do not read
their operands as arithmetic, so they take any value:

```ocaml
let n = 3
$?([[ %{n} -gt 2 ]])        -- n must be an Int
$?([[ %{name} == admin ]])  -- any value: it is text here
```

bash also reads the value of a variable as arithmetic where the variable is
an arithmetic operand: `$((X))`, `((X))`, an operand of `-eq` and the other
number tests in `[[ ... ]]`, an argument of `let`, and `$X` in an argument
of `declare`, `typeset` or `local`. So a `%{x}` in the value of `X=`,
`X+=`, `X[i]=` or `X=( ... )` must be an `Int` when the same command reads
`X` there. This also applies through a second variable: `Z=$X` passes the
value of `X` to `Z`.

```ocaml
$?(X=%{n}; echo $((X + 1)))       -- n must be an Int
$?(X=%{name}; echo "$X")          -- any value: X is not arithmetic
```

wand reads only the text of the one command. These still go to arithmetic
without a check, so do not give them a value that is not an `Int`:

- a value that reaches the variable through the output of a command, as in
  `X=$(cat %{f})`;
- a variable that a command reads in another shell, as in
  `X=%{y} bash -c 'echo $((X))'`, or in an `eval` text;
- a variable that comes from the environment, such as one that
  `Env.set` gave;
- an array subscript (`${a[X]}`), a `${s:X}` offset, and the old `$[X]`
  form.

**A list gives one argument for each element.** `%{xs}` with a `List` puts
each element in as one quoted argument, as `"$@"` does in a shell. An empty
list gives no argument. This is how a command takes a number of arguments
that the run decides:

```ocaml
let files = ["a b.txt", "c.txt"]
$(wc -l %{files})           -- runs: wc -l 'a b.txt' 'c.txt'

let none : List String = []
$(ls %{none})               -- runs: ls
```

The elements can be of any type that `%{...}` takes as one argument:
`String`, `Path`, `Int` and the others. Three places refuse a list, and the
error says why:

- A list that holds lists (`List (List String)`) has no one argument for an
  element. Flatten it first.
- A list between your own quotes (`"x %{xs}"`) would become part of one
  word. Take the quotes away, or join the list into one `String`.
- A list in `%!{...}` would make the shell read each element as source,
  which is never right for a list of file names. `wand t --fix` changes the
  `%!{` to `%{`.

When the type of the value is not known until the run (a parameter that
takes any type), the same rules are checked when the command is built.

A list splice in the command-word position (`$(%{argv})`) is a command word
that the run decides, as `%!{cmd}` is: under a narrowed `Shell(...)` it is
checked when the command starts, and `V-SHELL1` reports it.

**Raw interpolate — `%!{x}`.** wand puts the value into the command as shell
source, and the shell reads it. Use this form for a value that holds several
arguments, a pattern to expand, or a whole command:

```ocaml
let flags = "-l -a"
$(ls %!{flags} %{f})        -- runs: ls -l -a 'two words.txt'

let pattern = "./logs/*.log"
$(wc -l %!{pattern})        -- runs: wc -l ./logs/*.log   (the shell expands)

let cmd = "echo hello"
$(%!{cmd})                  -- runs: echo hello
```

Both work the same way in `$?()`.

**Which one to use.** Use `%{...}` for data: a path, a filename, an
argument. Use `%!{...}` for text that you wrote or built to be shell syntax.
`%!{...}` lets the value decide what runs:

```ocaml
let name = "x; rm -rf /tmp/z"
$(echo %!{name})            -- runs: echo x; rm -rf /tmp/z
```

That is why there are two spellings. Under `%{...}` a value is only an
argument to the command you wrote. A value from a file, from an environment
variable, or from the output of another command cannot change what runs.
Under `%!{...}` it can. Sometimes that is what you want, and `grep` finds
every site.

A `%!{...}` cannot take the other values in the command with it. If its
text opens a quote and leaves it open, or closes a quote that you opened,
the `%{...}` values after it would land where the shell reads them. wand
reads the command again when it builds it, with the raw text in place, and
refuses it if the quoting around any `%{...}` value changed. The error can
be caught with `try`.

Only a `String` can be shell syntax. A `%!{...}` over a value of any other
type, such as a `Path` from `FS.glob`, an `Int` or a `URL`, reads data as
shell source: a log file named `x;rm -rf ~.log` makes `$(gzip %!{p})` run
`rm`. `V-SHELL4` reports each such splice. It is a warning, and an error
under `--strict`, and `wand t --fix` changes the `%!{` to `%{`. A manifest also limits which commands each spelling can reach:
`uses {Shell(git, curl)}`. See [Manifests](#manifests).

Raw interpolation works only in a command. A string literal has no argument
boundaries, so it has nothing to quote for. `%!{...}` in a string is a lex
error. It is not another spelling of `%{...}`.

`test/wand/test_shell_interpolation.wand` gives a case for each rule
above.

Pipeline with `|>` threads the left-hand string as stdin to the command:

```ocaml
$(git log --oneline)
|> $(grep "fix")
|> $(wc -l)
```

The stderr of a command is the stderr of the script. It appears as the
command writes it. `$?()` captures it instead. Stdin changes neither
form.

Combined with regex:

```ocaml
$(git log --oneline)
|> String.lines
|> List.filter (Regex.match? r/fix|bug/i)
```

---

## Glob

`Glob` is a type of its own, not a `Path`. It is a pattern for a set of
files. A glob literal uses `*`, `**`, `?` or `[...]`:

```ocaml
*.wand              -- Glob
./**/*.ml           -- Glob (relative paths need ./ prefix)
**.wand             -- Glob (recursive, any depth)
/var/log/*.log      -- Glob
./file?.txt         -- Glob (? matches exactly one character)
./file[12].txt      -- Glob ([...] matches one of the characters listed)

./utils.wand        -- Path (no wildcards — unchanged)
```

`**/` is zero or more directories, as in bash's globstar and `.gitignore`:
`./**/*.ml` matches `a.ml` as well as `sub/b.ml`.

A name that starts with a dot is a name like any other. A shell skips it,
and wand does not: `*.txt` matches `.hidden.txt`, and `./**/*` goes into
`.git/` and `.cache/`. To match only those names, write the dot: `.*.txt`.

A pattern that starts with a bare word needs the `./` prefix. Each relative
path does. Write `./file*.txt`, not `file*.txt`. Without the prefix, `file` is
a name and `*.txt` is a glob literal. The line then means "apply `file` to
this glob". So wand answers:

```text
'file*.txt' should be written as './file*.txt'
```

`FS.glob` accepts a `Glob`, not a `Path`. Give it a `Path` and you get a
type error:

```ocaml
import FS

FS.glob    *.wand            -- List Path, searched from cwd
FS.glob_in ./**/*.ml ./src   -- List Path, searched from ./src
```

Both always return a list. The list is empty if nothing matches. Neither
raises. The results are sorted by name.

Each path from `FS.glob_in` starts with the directory you gave it:
`./src/lib/a.ml`, not `lib/a.ml`. `FS.list_dir` does the same. To get the
part below the directory, use `Path.relative_to`:

```ocaml
FS.glob_in ./**/*.ml ./src |> List.filter_map (Path.relative_to ./src)
```

wand matches a symlink like any other entry, and answers with the symlink
itself. The walk does not go through it. So each answer is under the directory
you named. A link out of that directory would add files that the directory
does not hold. A link back into it would send the walk round in a circle.

---

## Regular expressions

Regex literals use the `r/pattern/` syntax with optional flags `i`, `m`, `s`:

```ocaml
r/\d+/          -- one or more digits
r/foo/i         -- case-insensitive
r/^\w+/m        -- match at start of each line
r/[\xfb-\xfe]/  -- one byte from 0xfb to 0xfe
```

A byte is `\x` and two hex digits, inside a character class or outside one.

```ocaml
Regex.match?      r/\d+/ "abc123"          -- true
Regex.capture     r/(\w+)@(\w+)/ "a@b"     -- Some ["a@b", "a", "b"]
Regex.capture     r/(\w+)@(\w+)/ "nope"    -- None
Regex.replace     r/\d+/ "X" "a1b2"        -- "aXb2"
Regex.replace_all r/\d+/ "X" "a1b2"        -- "aXbX"
Regex.replace_all_with r/\d+/ (fn g -> "<" ++ List.head! g ++ ">") "a1b22"
                                         -- "a<1>b<22>"
Regex.split       r/\s+/ "a  b   c"        -- ["a", "b", "c"]
Regex.match_all   r/\d+/ "a1b22c333"       -- ["1", "22", "333"]
```

`capture` gives the whole match first, then one element per group, and
`None` when the pattern does not match. A group that matches nothing is an
empty string. Match on the answer:

```ocaml
match Regex.capture r/^(\w+)@(\w+)$/ line with
| Some [_, user, host] -> "%{user} at %{host}"
| _ -> "not an address"
```

`match_all` returns each match in order. The matches do not overlap. Use it
with an alternation pattern to make a simple tokenizer:

```ocaml
Regex.match_all r/[a-zA-Z_]\w*|[{}=,]|"[^"]*"|\d+/ "block{x=\"1\"}"
-- ["block", "{", "x", "=", "\"1\"", "}"]
```

Compile a pattern during the run, for example a pattern from the user:

```ocaml
match Regex.compile pattern with
| Ok re  -> Regex.match? re input
| Error e -> false
```

---

## Errors and `try`

An operation that can fail returns a `Result`. Its `!` sibling raises
instead. `try` runs an expression and turns a raise back into a `Result`. So
you choose the place where raising code becomes a value again:

```ocaml
try (FS.read_file! ./config.toml)   -- Result String String
try (1 + 1)                          -- Ok(2)
```

The error holds the message from the raise, and no source position. It says
what went wrong, not where.

`try` is the only form that captures a raise. It is a fixed handler over the
machinery that `handle` opens up.

---

## Effects

A signature says what a function does to the machine. It does not stop at
what the function does to its arguments. The effects come after `!`:

```ocaml
FS.read_file!   Path -> String ! {FS.Read, Raise}
FS.exists?      Path -> Bool ! {FS.Read}
Map.get!        String -> Map 'a -> 'a ! {Raise}
String.upper    String -> String
```

### What you write, and what you only read

| | |
|---|---|
| Effect labels — `{FS.Write, Shell}` | **Rarely written.** They are inferred from the builtins your code reaches, and a script normally writes none. Written, they are checked rather than assumed — see below. |
| Operation names — `FS!read_file` | **Written only in a handler case**, when intercepting that operation in a test. |
| Everything else | Ordinary wand. Effects follow from the builtins your code reaches. |

So writing a script means writing no effects at all. You read them back from
`wand t`, `wand d`, and the interactive session.

### Writing them down

A written type can carry effects. The printer emits four shapes, so a
signature from `wand t` pastes back as an annotation:

```ocaml
Unit -> String ! {Shell}          exactly these
Unit -> String ! {Shell | 'e}     at least Shell, plus whatever 'e is
'a -> 'a ! 'e                     a variable, and nothing known
Int -> Int                        nothing written: inferred, as usual
```

Where a type takes several arguments, only the innermost arrow carries
them. An inferred type does the same. One argument of several does nothing
until the last one arrives.

wand **checks** written effects. It does not assume them. Declare fewer
effects than the body performs, and you get a type error. An annotation cannot
narrow what a function does:

```ocaml
let f : Unit -> String ! {Shell} = fn () -> $(git status)
-- type error: the type allows {Shell}, but the body performs Raise
```

Use this in one case: the type must say that the effects of one part are the
same as the effects of another part. To say that, name the same variable
twice. There is no other way. Inference cannot see a relationship that the
type does not mention. A field that holds a function is the case that needs
it. See
[A function kept in a field keeps its effects](#a-function-kept-in-a-field-keeps-its-effects).
Everywhere else, write no effects and let wand infer them.

### The labels

Twelve, and a script cannot define more:

| Label | Means |
|---|---|
| `Clock` | waits; how long the call takes depends on wall-clock time |
| `Shell` | runs a subprocess, or names one with `$*(...)` |
| `Net` | sends bytes to a host outside this machine |
| `Net.Listen` | accepts connections on a port of this machine |
| `FS.Read` | reads from the filesystem |
| `FS.Write` | creates, changes or removes something on disk |
| `Env` | reads or changes environment variables |
| `IO` | reads or writes the program's own streams |
| `Proc` | ends the process; nothing catches this |
| `Random` | draws from entropy; will not answer the same twice unless the seed is pinned |
| `Shared` | reads or updates state that changes, held in a `Shared` |
| `Raise` | can raise instead of returning |

A label answers one question: what can this touch? So a label is coarse. It
must fit in a signature, and you must be able to hold all twelve in your
head.

### What earns a label

Three things justify one, and the twelve divide between them:

| Justification | Labels |
|---|---|
| Reach — the call touches something outside the program | `Shell`, `Net`, `Net.Listen`, `FS.Read`, `FS.Write`, `Env`, `IO`, `Proc` |
| Non-determinism inside one run — two calls can disagree | `Clock`, `Random`, `Shared` |
| Control flow | `Raise` |

The third row is why `Raise` appears in a signature and never in a manifest.
See [`Raise` is not part of a manifest](#raise-is-not-part-of-a-manifest).

A call that fits none of the three carries no effect, however far outside the
language the value came from. `Proc.args` and `Proc.pid` are the cases:
argv and the pid are handed to the process before it starts and never
change. Reading either touches nothing, and two reads in a run cannot
disagree, so neither is an effect and neither belongs in a manifest — a
manifest that named them would bound nothing.

"Never changes" is the whole of it, and it is a claim about *this* run. The
environment fails it because `Env.set` exists, so `Env.get` stays an effect
even though a script may only ever read. A `Par` worker runs in wand's
own process rather than a second one, so `Proc.pid` holds across branches; were wand to
fork, it would not, and `pid` would earn a label under the second row.

### They are inferred, however deep

```ocaml
let fetch () = $(curl https://example.com)
let sync ()  = fetch ()

sync            -- Unit -> String ! {Raise, Shell}
```

Nothing above is annotated. `$()` runs a command, and it raises if the
command exits non-zero. So it carries `{Raise, Shell}`. `$?()` returns a
`ShellResult` instead, so it carries `{Shell}` only. `$NAME` reads the
environment, so it carries `{Env}`. In a string, write it `%{$NAME}`, because
a `$` in a string is text.

This holds through a function that calls itself, and around a group of
functions that call each other:

```ocaml
let countdown n =
  if n == 0 then () else let () = IO.println "%{n}" in countdown (n - 1)

countdown       -- Int -> Unit ! {IO}
```

### `try` and `handle` take effects away

`try` converts a raise into a `Result`, so `Raise` does not escape it:

```ocaml
fn () -> $(git status)          -- Unit -> String ! {Raise, Shell}
fn () -> try ($(git status))    -- Unit -> Result String String ! {Shell}
```

This is why an operation and its `!` sibling differ by one effect. The plain
one is `try` over the raising one:

```ocaml
FS.read_file!   Path -> String ! {FS.Read, Raise}
FS.read_file    Path -> Result String String ! {FS.Read}
```

A handler removes an effect when its cases cover **every operation that
effect carries**:

```ocaml
fn () -> handle (Proc.exit 1) with
         | Proc!exit _ k -> k 0        -- Unit -> 'a
```

`Proc` is gone. It carries one operation, so one case covers it. Nothing
left in the body can end the process.

Covering some of them is not enough:

```ocaml
fn () -> handle $(git push) with
         | Shell!run _ k -> k "ok"     -- Unit -> String ! {Raise, Shell}
```

`Shell` stays. It carries six operations: `command`, `run`, `stream`,
`run_quiet`, `capture` and `exit_code`. The five that this handler does not
name still reach the real shell. A signature without `Shell` would describe a program that does not
exist.

[Effect handlers](#effect-handlers) lists each operation. That list groups
them by family, not by effect. The `FS!` operations belong to `FS.Read` and to
`FS.Write`. Cover every operation of one effect to discharge that effect.

`Raise` stays for the same reason, on a smaller scale. An effect set records
which effects happened, not which operation caused them. So wand cannot tell
the raise of `$()` from the raise of another call in the same body. To remove
one is to remove both.

Both cases err in the same direction. To keep an effect that cannot happen
is imprecise, and the manifest says so. To drop an effect that can happen is a
lie, and then the manifest means nothing. A handler that wants the effect gone
names each operation.

A case that names an operation which does not exist is a type error. The
error suggests the nearest real name. Without the check, a mock with a typo
intercepts nothing, and the real effect runs.

### A function kept in a field keeps its effects

A field can hold a function. The declaration does not say what that function
performs, because there is nowhere to write it:

```ocaml
type Action = Action (Unit -> String)

let a = Action (fn () -> $(git push))
let fire x = match x with | Action f -> f ()
```

wand takes the effects from the value that builds the field. So `fire`
performs `Shell`, and a file that calls it declares `Shell`. A named field
behaves the same way, through dot access or through a match.

Building the value performs them too, so the file that writes
`Action (fn () -> $(git push))` declares `Shell` as well. That is what holds
when the value goes to another file: the file that calls the field there
reads the declaration afresh, and does not know what was stored. A function
that builds such a value carries the effects on its own arrow. `Raise` is the
exception, since building a value with named fields raises nothing; the call
that raises is charged where it is made.

A field can take a function and pass its effects on. To say so, name the
same variable twice. The effects of a written type are part of that type:

```ocaml
type Testing 'a 'b(
  raises: ((Unit -> 'b ! 'e) -> TestOutcome ! 'e),
  ...
)
```

A call to `t.raises` now performs what the thunk performs. A test whose
thunk runs a command declares `Shell`, like any other code. Without the `'e`
the two sides are unrelated, and the effects of the function stop at the
field.

### Effect variables

A function that passes effects through carries a variable, not a fixed set.
Write it `'e`. It ranges over effects, as `'a` ranges over types:

```ocaml
List.map   ('a -> 'b ! 'e) -> List 'a -> List 'b ! 'e
```

`List.map` performs what its function performs, and no more. Give it a shell
command and you get `{Raise, Shell}`. Give it arithmetic and you get
nothing.

An effect set can be partly known. `{Raise | 'e}` means "raises, and also
whatever `'e` becomes". The `|` separates what is known from the rest.

### What inference promises

A signature can name an effect that a function does not always perform. It
never leaves out one that the function does perform. Two calls in one body can
both have undetermined effects. They share the unknowns of the scope, so an
effect proved for one belongs to both. This is what makes a signature worth
reading. A missing effect is a lie. An extra effect is only imprecise.

---

## Manifests

A file may declare what it is allowed to do:

```ocaml
uses {FS.Write, Shell}
```

This is the one place where you write effect labels. The manifest goes
first, before everything but a shebang and comments. A reader sees the bound
without a search. A manifest that could be anywhere is worth no more than no
manifest.

A file without a manifest is unconstrained, so casual scripts pay nothing.

### Doing more than you declared is an error

wand checks the manifest against everything that the file defines. It does
not check only what a run performs. A function that runs a command still runs
it when another file imports it and calls it.

```console
$ wand t deploy.wand
Error: type error: 'publish' performs Shell, which the manifest does not allow.
       The manifest should be:  "uses {Shell(rsync), FS.Write}"
```

The error names the binding that introduced the effect. It also gives the
line to write, so you copy it instead of working it out. If every command word
in the file is literal, the suggested `Shell` names the binaries it saw. See
[Naming the binaries](#naming-the-binaries-shellgit-curl). If one word is not
literal, the suggestion is bare `Shell`.

### Declaring more than you use is a warning

```text
warning: 1:1: A-USES1: the manifest permits Shell, which this file does not
         use; it could be "uses {FS.Write}"
```

To permit more than you need is the safe direction. A build that failed here
would punish caution. So this stays advisory, and `--strict` leaves it
alone.

### Performing effects without saying so is a warning

```text
warning: 1:1: V-USES2: this file performs Shell, FS.Write and does not say
         so; it could declare "uses {Shell(rsync), FS.Write}"
```

A file without a manifest is legal, and it always will be. A casual script
must not pay for a feature that it did not ask for, so this never fails a
build. A manifest is worth writing only if it makes the file easier to read.
wand has already inferred the effects, so the linter gives you the exact line
instead of a note about its absence.

### `Raise` is not part of a manifest

A manifest bounds what a file can do to the machine. `Raise` is control
flow. A `!` name shows it, and so does each signature. To include it would put
`Raise` in almost every manifest, and it would say nothing about what a file
can reach.

### A subprocess is outside every label

The twelve labels describe what this file's wand code does. `Shell` says a
subprocess starts, and names which binary. What that binary then does is
outside all twelve, `Shell` included:

| the file declares | the subprocess can | the label not declared |
|---|---|---|
| `Shell(curl)` | send bytes to any host | `Net` |
| `Shell(cat)` | read any file | `FS.Read` |
| `Shell(rm)` | remove any file | `FS.Write` |
| `Shell(printenv)` | read the environment | `Env` |
| `Shell(sleep)` | wait | `Clock` |

Each of those files typechecks. So a narrowed `Net` bounds where `HTTP`
sends bytes, not where the script does, and a file with no `Net` still
reaches the network if it runs something that can. The same holds for every
other label beside `Shell`.

This is not a gap waiting to be closed. wand reads the file, not the binary:
there is nothing in `curl` for a typechecker to look at, and a label wand
cannot infer is a label wand cannot check. Making `Shell` imply the other
nine would be truthful and useless -- every script that runs `git` would
declare `Net`, `FS.Read`, `FS.Write` and `Env`, and the labels would stop
telling a reader anything.

What the manifest gives you is the name of each binary a script starts, on
the first line, where a reviewer sees it without a search. What bounds what
those binaries do is the thing that bounds processes: a sandbox, a
container, a user with no route to the network.

### Naming the binaries: `Shell(git, curl)`

Bare `Shell` says that the file runs commands. It does not say which ones.
The manifest can narrow it to the binaries that the file may run:

```ocaml
uses {Shell(git, curl), FS.Write}
```

Write each name as it appears inside `$()`. `Shell(git, docker-compose,
node.js, g++, /opt/bin/deploy)` all work without quotes. Use quotes only for a
name that wand cannot lex as one name, such as `"7zip"` or a name with a
space. Bare `Shell` stays legal and means any binary.

One subprocess is outside this: the `curl` that `HTTP` sends bytes through.
A narrowed `Shell` bounds what *this script* runs, and the transport is not
that. See [Naming the hosts](#naming-the-hosts-netapigithubcom). The list bounds which binaries start, and not what
they do once they have — see
[A subprocess is outside every label](#a-subprocess-is-outside-every-label). It is the honest
spelling for a script that is open-ended. `Shell()` is a parse error: a file
that runs nothing drops the label.

**A word may be a pattern.** `*` stands for part of a name, and stops where
a binary name's parts divide, which is at a `/`:

```ocaml
uses {Shell(docker-*)}        -- docker-compose, docker-credential-osx
uses {Shell(./scripts/*)}     -- ./scripts/probe.sh, not ./scripts/a/b.sh
```

This is what a shell glob does with `/`, so there is no third convention to
learn. A level deeper is written with a second `*`.

The rule above about a name without a path still holds, and it is worth
seeing together with a pattern: `docker-*` names no path, so it matches the
binary's own name wherever it is found, and admits a `docker-compose`
anywhere on `PATH` — exactly as `git` admits `/usr/bin/git`. A word that
does name a path, like `./scripts/*`, is matched whole. A manifest word is not a `Glob` value: `Glob` is
a type about paths, with rules about `./` prefixes that mean nothing here.

`Shell(*)` is an error. A pattern that admits everything is bare `Shell`
spelled at greater length, and the error says to write that instead.

A pattern costs something, and it is worth saying plainly: a reviewer no
longer reads the exact set of binaries off the first line. The claim weakens
from *these names* to *names of this shape*. It is still far narrower than
bare `Shell`, and the alternative is a line that grows a word per binary
until nobody reads it.

**A suggestion never contains a pattern.** `wand t` and `wand t --fix` write
the literal words they read, because a suggestion that widened past what it
observed would be inventing permission. For the same reason, `A-USES1`
leaves a pattern alone rather than reporting it unused: a pattern claims a
shape rather than a name, and the fix would delete a deliberate choice.

What is checked, and when:

- **`wand t` checks each literal command word.** A command word is the first
  word of a `$()`, a `$?()` or a `$*()`. It is also the first word after a top-level
  `|`, `&&`, `||`, `;` or a newline. A word that the list omits is a type error. The
  error names the word and the manifest line that admits it. wand skips a prefix
  assignment, so `$(FOO=1 git status)` checks `git`. It skips a redirection
  and its target. It honours quoting, so a `|` inside an argument separates
  nothing. A subshell `(...)`, a substitution `$(...)` and a backtick span
  are command positions of their own, wherever they appear.
  `$(echo $(whoami))` needs `whoami` in the list, as much as it needs
  `echo`. `$((...))` is arithmetic. The shell runs nothing there, so wand
  checks nothing.
- **A command word that the run decides** — `$(%!{cmd} ...)` — is checked
  at the spawn. wand checks the resolved command line against the same
  list. A miss raises, and you can catch it. Nothing spawns. The check
  lives in the default handler, so a test mock never trips it, and neither
  does a `--dry-run` rehearsal. `V-SHELL1` reports each such site. It is a
  warning, and an error under `--strict`, for a repository that wants each
  command word readable from the text.
- **A `%!{...}` anywhere in a command** is checked at the spawn too, even
  when the first word is a literal. The splice can add words, or a `;` and a
  further command, so `$(gzip -9 %!{p})` can run more than `gzip`.
  `V-SHELL1` reports it, and says that the splice is the reason.
- **A command runs to the end of its line.** A newline inside `$()` starts a
  second command, as it does in a shell script, so a command broken over two
  lines for width runs as two. End the line with `\` to continue it, which
  is what a shell reads too. `V-SHELL2` reports the break, and `wand t --fix`
  writes the `\`. A newline before the first word or after the last one
  separates nothing, so a command can open on the line under `$?(` and
  close with `)` on a line of its own. `wand f` keeps each `\` and its line
  break. It indents the continued lines one step past the line that opens
  the command, and puts a `)` that follows a break under that line. Inside
  quotes, and where a `\` joins two halves of one word, it changes nothing:
  there the spaces are part of what the command runs.

  ```ocaml
  let r = $?(cd /tmp && \
    git status --short \
  )
  ```
- **You cannot narrow shell control flow.** A reserved word in command
  position is a type error under a narrowed manifest, as in
  `$(for f in *; do ...; done)`. Neither check can bound what the body runs.
  The message tells you to write the loop in wand, or to declare bare
  `Shell`.

What counts as the binary:

- **A wrapper is the thing you allow.** wand checks `env`, `xargs`,
  `sudo`, `sh -c` and `time` as themselves. It never looks past them. To
  allow `sh` is to allow anything, and the manifest shows that. That is the
  point.
- **An entry without a slash matches the word's final path component**
  (`git` admits `/usr/bin/git`); an entry with a slash matches exactly.
- **The bound is per file.** The manifest of a file governs the `$()` sites
  written in that file, however far the function is passed. The commands of an
  imported helper answer to the first line of the helper. A manifest is an
  audit surface against drift and accident. It is not a sandbox. Hostile
  code writes `Shell(sh)`, where you can see it.
- **A call runs the commands of the function it calls.** A script that
  calls `K.apply!`, where `apply!` runs `kubectl`, runs `kubectl` too. So
  `uses {Shell(kubectl)}` is correct for that script, and a word that a
  called function runs and the list omits is a type error. Only the
  functions that the file names count. A function that the file does not
  name adds nothing. wand reads the words from the text of the module. A
  function counts when the file names it, also when the file only passes
  it to another function. A function that runs a command whose word is not
  written out, in a module with bare `Shell`, can run any binary. A file
  that names such a function cannot narrow `Shell`, and the error tells
  you to declare bare `Shell`.

`wand t` suggests the narrowed form when every command position in the file
is literal: `it could declare "uses {Shell(git, curl)}"`. The words include
the words of the functions that the file calls. If one position is not
literal, it suggests bare `Shell`. A listed binary that no command runs is
an `A-USES1` warning, with the trimmed line. wand judges that only in a file
where every position is literal. An interpolated site may be the place where
the unused binary runs.

The two checks cover every command that a script can express. `$()`, `$?()`
and `$*()` are the only command forms in the scope of a script, and the
first two are the last one run. `Shell.run!`, `Shell.run` and `Shell.query`
spawn, and each takes a `Command` that one of those forms built — no String
becomes one, so a command reaches a spawn only through the site that wrote
its words. The raw process builtins are reachable only from the module
bodies of the standard library.

---

### Naming the hosts: `Net(api.github.com)`

`Net` says that the file sends bytes to a host outside this machine. Bare
`Net` admits any host; the manifest can narrow it to the ones the file may
reach:

```ocaml
uses {Net(api.github.com, hooks.slack.com)}
uses {Net(*.internal.example.com)}
```

The narrowing unit is the **host**, not a path. The host is what answers the
question a reviewer is asking, which is where the data goes. A path list
grows long, drifts on the first API change, and invites a manifest to be
read as an authorization boundary, which it is not.

A word may be a pattern, on the same rule every narrowed label uses, with
`.` as the separator: `*.example.com` admits `api.example.com` and refuses
both `a.b.example.com` and the bare `example.com`, which is what a TLS
certificate does with the same spelling. `Net(*)` is an error — write bare
`Net`.

**The host is checked as written. wand resolves no DNS.** `Net(example.com)`
does not stop a connection to an address the script writes out, any more
than `Shell(git)` peels a wrapper. The manifest bounds the text, and that is
the whole of what it claims.

**A narrowed `Net` bounds `HTTP`, not the script.** A subprocess sends bytes
without any `Net` at all: `uses {Shell(curl)}` typechecks and reaches any
host. So `Net` answers where *this file's* `HTTP` calls go, and a file that
also declares `Shell` is bounded by whichever of the two is wider. See
[A subprocess is outside every label](#a-subprocess-is-outside-every-label).

A request is checked against the manifest of the file that wrote its URL,
and so is every redirect it follows — a 302 is the one thing that can send a
body to a host nobody wrote down. A host the run decides is checked when the
request is made rather than at `wand t`; `V-NET1` reports a request built
that way, as `V-SHELL1` reports a command word decided the same way.

### Naming the ports: `Net.Listen(:8080)`

`Net.Listen` says that the file accepts connections on a port of this
machine. It is apart from `Net`, so a manifest shows where a file sends and
where it serves as two things. Bare `Net.Listen` admits any port, and the
manifest can name the ones the file may listen on:

```ocaml
uses {Net.Listen(:8080, :8443)}
```

A port the run listens on that the list does not name raises when the
listening begins.

> **The transport runs `curl`.** wand has no TLS of its own yet, so bytes
> reach a host through a subprocess. That subprocess is not bounded by a
> narrowed `Shell`: `Shell(git)` means only `git` runs *from this script*,
> not that only `git` runs. `--trace` reports the request, and moving TLS
> in-process later will change no script.


## Effect handlers

`handle` intercepts the effects that an expression performs. Use it for
tests, and at a boundary. The most useful case is a script that runs commands
or writes files: `handle` runs it and lets it touch nothing:

```ocaml
test "deploy pushes once" (fn t ->
  let outcome =
    handle deploy () with
    | Shell!run _ k -> k "mocked output"
  in t.eq outcome "done")
```

A case names the operation that it intercepts. The name is the call you
would make, with a `!` in place of the dot. You call `FS.read_file`. You
intercept `FS!read_file`:

```ocaml
| FS!read_file path k   -> k "fake contents"
| Shell!run cmd k       -> k "mocked output"
| Env!get name k        -> k "value"
| IO!println text k     -> k ()
```

The part before the `!` is the effect family, which is why `$()` is
`Shell!run` even though there is no `Shell` module: families are the same
words that appear in a signature's effect set.

Several functions can share one operation. `FS.read_file` and
`FS.read_file!` both perform `FS!read_file`, so a test mocks reading a file
once rather than once per wrapper.

One case can intercept more than one operation. Write each operation after
a `|` before the `->`. Each one names the continuation with the same name,
and binds the same names with the same types:

```ocaml
| FS!write_file _ k | FS!append _ k | FS!create_file _ k -> k ()
```

A `return` case cannot share a case with an operation. [Several patterns in
one arm](#several-patterns-in-one-arm) gives the full rule.

A name that is not an operation is a type error, with the nearest real one
suggested. A mistyped case would otherwise intercept nothing, and the effect
it was written to hold back would run for real.

To intercept an operation is not to remove its effect from the signature.
The mock above still reports `Shell`. It does not cover `Shell!command`,
`Shell!stream`, `Shell!run_quiet`, `Shell!capture` or `Shell!exit_code`, and
those five would reach the real shell. [`try` and `handle` take effects away](#try-and-handle-take-effects-away)
says what a handler must cover to drop an effect.

A case binds two things: the argument of the operation, and a continuation
`k`. Call `k` with a value, and the intercepted code continues with it. wand
checks both against the operation. So a case cannot read a path as a `String`,
and it cannot resume a read with an `Int`:

```ocaml
| FS!write_file (path, _) k -> path ++ "!" ++ k ()
-- '++' joins two strings or two lists, and this is Path; Path.to_string gives its text

| FS!read_file _ k -> k 42
-- expected String, got Int; Int.to_string gives its text
```

`Shell!run` and `Shell!capture` are the exception. Each one carries a
command, or a command and the stdin for it. There is no single payload type to
check a case against, so wand leaves these two open.

`Shell!command` is the making of a command rather than the running of one.
It carries the resolved command line and resumes with the line to use, so a
case reads every command a body names — including one it never runs — and
may substitute another:

```ocaml
| Shell!command c k -> k c            -- what the default handler does
```

It resumes with a `String`, not a `Command`: wrapping the answer is the
literal's own job, which is what keeps a `Command` something only a command
form can build.

Operations that get the same answer can share one case. Write each
operation after a `|` before the `->`. Each one names the continuation with
the same name, and binds the same names with the same types, as the patterns
of a `match` arm do:

```ocaml
handle thunk () with
| FS!write_file _ k | FS!append _ k | FS!create_file _ k -> k ()
```

A `return` case cannot share a case with an operation.

A `return` case transforms the result when the body finishes normally:

```ocaml
handle
  let () = FS.write_file! /etc/hosts "..." in
  "done"
with
| FS!write_file (path, _) k -> k ()
| return s -> s
```

A case that answers on its own, without resuming, writes `_` for the
continuation:

```ocaml
| Shell!run _ _ -> "mocked"
```

The intercepted code stops there, and it gives back what it holds. A `with`
inside it releases on the way out. So a mock cannot leak the resources of the
code that it replaces.

A continuation resumes once, and only inside its case. A case that returns
a function which calls `k` later has already answered without resuming, so
the body is gone by then, and the call is an error that says so. Calling `k`
twice is an error too.

The operations you can intercept are the builtins that touch the world
outside. **Each name is the function you call, with a `!` where its dot
would be**: you call `FS.read_file`, you intercept `FS!read_file`. A `!`
sibling performs the same operation as its plain form, so `FS.read_file!`
is `FS!read_file` too. That is the whole naming rule, and it is there so
there is nothing extra to remember.

| Family | Operations |
|---|---|
| `Shell` | `command`, `run`, `stream`, `stream_err`, `run_quiet`, `capture`, `exit_code`, `spawn`, `read_line`, `read_err_line`, `read`, `read_err`, `write`, `close`, `stop` |
| `FS` | `read_file`, `stream_lines`, `write_file`, `write_atomic`, `write_lines`, `write_lines_atomic`, `append_lines`, `append`, `create_file`, `delete`, `delete_tree`, `copy`, `copy_tree`, `rename`, `mkdir`, `list_dir`, `glob`, `exists?`, `file?`, `dir?`, `size`, `mtime`, `cwd`, `temp_file`, `temp_dir`, `lock`, `lock_wait`, `unlock` |
| `Net` | `http`, `download`, `listen`, `accept`, `read_line`, `read`, `write` |
| `Hash` | `file` |
| `Env` | `get`, `set`, `clear`, `all`, `home`, `user`, `read` |
| `IO` | `print`, `println`, `print_err`, `println_err`, `read_line`, `read_all`, `flush`, `stdin_lines` |
| `Proc` | `exit` |
| `Clock` | `sleep`, `now`, `timed` |
| `Random` | `int`, `float`, `seed` |
| `Shared` | `get`, `update`, `wait` |

The family is usually the effect's own name, and `Hash` is the exception:
`Hash.file` reads a file, so it carries `FS.Read` and is intercepted as
`Hash!file`. The family names where the function lives; the effect it
carries is in the signature.

One operation can serve several functions where they do the same thing:
`JSON.read_file` performs `FS!read_file`, so a test that mocks reading a
file mocks it once rather than once per format. `Random!int` is the draw
behind `Random.choose`, `Random.shuffle` and `Random.hex`.

Type `FS!` in an editor, and it lists them. Each entry says what the
operation carries and what performs it. The editor reads the table that the
typechecker reads. Nothing performs `Shell!run_quiet` or `Shell!exit_code`. A
case for either one is legal, and it never fires.

There is no `perform` keyword. A script cannot define an effect operation.
It can only intercept a built-in one.

Use `handle` at a boundary: to mock in a test, to audit what another module
attempts, or to retry. `try` and `Result` handle errors. `handle` is not a
control-flow form.

### What a handler discharges

An effect leaves the signature — and the manifest — only when **every**
operation carrying it is handled. A case intercepts one operation, and a
label covers several:

```ocaml
handle $(git push) with
| Shell!run _ k -> k "ok"          -- Shell stays: command, stream and capture still run
```

Erring this way over-reports. Erring the other way is what let a file whose
manifest was `uses {IO}` run any command it liked.

Handle all of them and the effect is gone, including when the body arrives
as a parameter — which is how a handler worth reusing is written:

```ocaml
let safely thunk =
  handle thunk () with
  | Proc!exit _ k -> k 0

-- safely : (Unit -> 'a ! {Proc | 'e}) -> 'a ! 'e
```

The argument asks for a thunk that *may* exit and answers one that cannot,
so the file needs no `Proc` in its manifest. Asking for the effect does not
turn a thunk that never performs it away: `safely (fn () -> 42)` typechecks,
for the same reason `Par.timeout 1s (fn () -> 42)` does.

A demand is not a deed. An effect that appears only on an argument's arrow
is something the caller may bring, so it does not reach the file's manifest.
An effect the file performs lands on an arrow the file returns, and those
always count.

---

## Interfaces

An interface is a contract on a **module**: the functions that module must
provide. It is what lets a parameter be a module.

wand passes a module around as a value already:

```ocaml
let Ints = import Int
Ints.max 3 7         -- 7
```

What was missing was a type to give a parameter that is one. An interface is
that type.

```ocaml
-- Ranking.wand
interface Ranked 'a(top: 'a -> 'a -> 'a, bottom: 'a -> 'a -> 'a)

-- Ints.wand
import ./Ranking

implement Ranking.Ranked Int =
  let top a b = if a > b then a else b;
  let bottom a b = if a < b then a else b

-- main.wand
import ./Ranking
import ./Ints

let biggest (m: Ranking.Ranked Int) a b = m.top a b

biggest Ints 3 7     -- 7
```

An interface is declared the way a type is — a name, its parameters, and a
list of named things with their types. The type parameter is instantiation,
not dispatch: `implement Ranked Int` binds `'a` to `Int`, so `top` in that
implementation has to be `Int -> Int -> Int`.

Nothing is registered anywhere, nothing is hoisted, and no implementation is
looked up from a value. The caller passes the module, and a module is
already a value, so an interface adds nothing at run time.

### An implementation is a run of bindings

`implement` takes a run of `let` bindings, separated by `;`. There is no
bodyless form: a module conforms by having the implementation written in it.

```ocaml
implement ord.Ranked Int =
  let top a b = if a > b then a else b;
  let bottom a b = if a < b then a else b
```

The `;` separates siblings rather than nesting one binding inside the next.
Each binding is the module's own and lands exactly where writing it as a
top-level `let` would put it, so `Int.top` is one of `Int`'s bindings like
any other. A run of comments above a member is its doc, as it is anywhere
else.

That shape is what closes the orphan problem. Bindings land in the file they
are written in, so an implementation cannot be written anywhere but the
module it is about. There is nothing to refuse and no rule to state.

The block is checked against the contract. A member the interface declares
and the block does not provide is an error; so is a member the interface does
not declare, which belongs outside the block as a binding of its own; so is a
member whose type does not match, reported at the member.

A member's effects bound what any module implementing it may perform, so
they have to say something. An effect variable that no argument determines
is refused where the interface is declared:

```ocaml
interface Poly(go: Unit -> String ! 'e)
-- type error: 'go' answers with effects ''e', and no argument of it names
-- ''e', so the effects are not bounded
```

The effects a caller sees are read from the declaration, and the declaration
never meets the implementation — so an unbounded variable would let a module
performing `Shell` answer to the member while the caller was told nothing.
Write what the member performs, or leave the effects off where it performs
none.

A variable an argument also names is the ordinary higher-order shape and
stays legal, because there the caller's own function settles it:

```ocaml
interface Mapper(each: (Int -> Int ! 'e) -> List Int -> List Int ! 'e)
```

### Conformance is nominal

`implement` is what makes a module fit. A module with the right members by
accident does not, so being a `Ranked` is something a module says rather than
something a reader works out.

```
this module does not implement ord.Ranked, which it would have to declare
with 'implement ord.Ranked Int' in its own file
```

### An interface belongs to the module that declares it

Reached through the name a file bound for that module — the rule a type
follows. There is no bare form for an imported interface, so `ord.Ranked`
says which module's `Ranked` it means and two modules declaring one name
cannot collide. The file that declares one writes it bare, having nothing to
qualify it with. A destructuring binds no namespace, so it brings none.

A bare name that is only reachable qualified says which spelling to write:

```
'Ranked' is an interface, and one is reached through the module that
declares it: write 'ord.Ranked'
```

### Loading a module at run time

An import is fixed when a file is checked. `Wand.load!` is how a running
program takes a module it did not start with — a plugin, or a file a user
just wrote — and it takes it as a module of an interface.

Every interface has a derived member, `loader`, that names it:

```ocaml
import Wand

import ./Shapes                -- interface Shape(area: Int -> Int ! {Random})

let m = Wand.load! Shapes.Shape.loader ./plugins/square.wand
m.area 3                       -- m : Shapes.Shape
```

`Wand.load! : Loader 'a -> Path -> 'a ! {FS.Read, Raise}`. Nothing of the
file runs until all of these hold:

- it checks, as `wand t` would check it;
- it declares `implement` of the interface the loader names;
- it performs, in its functions and at its top level, only what the
  interface's members allow. A file that claims `Shape` and prints is
  refused, whatever its `uses` line says.

A file may implement several interfaces, and it loads as any one of them
whose members allow all it performs. A member performs what its interface
declares for it, so a file that implements `Shape` performs `Random`.

Then it runs as an import does. A module it imports that the program loaded
already is the same module, so the two share its state and its types.
Loading the same path again reads the file again, which is how a program
takes a new version of it. Each load is a module of its own, so a module
from an earlier load keeps its own types. `Wand.load` gives an `Error` where `load!` raises.

### `Ord` is built in

`Ord` is declared by the compiler rather than by a file, because it belongs
to no module: a type is ordered whether or not anything was imported. So it
is written bare, the way a built-in type is, and there is nothing to qualify
it with.

```ocaml
interface Ord 'a(
  max: 'a -> 'a -> 'a,
  min: 'a -> 'a -> 'a,
  clamp: 'a -> 'a -> 'a -> 'a,
  between?: 'a -> 'a -> 'a -> Bool
)
```

The eleven ordered types implement it, each in its own file, so `Int.max` is
one of `Int`'s bindings and `Ord` is what says it answers to something. One
function serves all of them:

```ocaml
import Int
import Size

let biggest : Ord 'a -> 'a -> 'a -> 'a = fn m a b -> m.max a b

biggest Int 3 7          -- 7
biggest Size 4KB 100MB   -- 100MB
```

A declaration cannot take a built-in interface's name.

### An interface is not the constraint system

`Ord` also names the constraint that `<`, `>`, `<=` and `>=` check, and
deliberately: both say "this type is ordered". They are two mechanisms for
where an implementation comes from, never two properties.

A binary operator has nowhere to take a module — `a < b` has two operands and
no room for a third thing — so the constraint is what an operator checks, and
the interface is what a caller passes. They cannot be confused when written
either, since a constraint is only ever written after `'a:`.

`Num`, `Add` and `Concat` cannot become interfaces for the same reason. Resolving an
operator would mean finding the implementation from the type of its operands,
which is a lookup keyed by interface and type — a registry, and with it the
orphan, the duplicate and the visibility rule. So the constraints stay a
closed set of four, and a user type still cannot be compared with `<`:

```ocaml
type S = Zulu | Alpha
List.sort [Alpha, Zulu]     -- [Zulu, Alpha], through the constraint
Zulu < Alpha                -- type error: S is not ordered
```

---

## Resource brackets

You must give some things back: a temp file, a lock (`FS.lock`), a directory
that you changed into. `with` acquires one, binds it, runs a body, and releases it:

```ocaml
with FS.temp_file "build_" ".tar" as archive ->
  let () = FS.write_file! archive contents in
  publish! archive
```

**A `with` always releases, however the script ends.** It releases when the
script returns, when it raises, and when it calls `Proc.exit`. It releases when
a handler answers without resuming. It releases on Ctrl-C and on a `kill`.
There is no `defer`, no `trap`, and nothing to remember at each exit.

There is one exception: a process that is destroyed, not stopped. `kill -9`
and a power loss take the program away. It runs nothing on the way out.
Nothing can cover that.

`Proc.exit n` still exits with `n`. It releases first, then stops. An
interrupt exits 130. A `kill` exits 143. A reader that closes the output of
the script, as in `wand report.wand | head -3`, ends it with 141. A shell
reports the same codes, so nothing downstream learns a code that only wand
uses. A closed reader stops the script as the other two do. The brackets
around it release first.

Brackets nest, and release innermost-first:

```ocaml
with FS.temp_file "wand_" ".txt" as scratch ->
with FS.temp_file "wand_" ".log" as log ->
  ...
```

### A resource is a description

`FS.temp_file "wand_" ".txt"` creates no file. It describes how to create
one and how to remove it. So you can name it, pass it to a function, and use
it more than once. Each `with` acquires again:

```ocaml
let scratch = FS.temp_file "wand_" ".txt"

let first  = with scratch as p -> Path.to_string p
let second = with scratch as p -> Path.to_string p   -- a different file
```

Build your own with `Resource.make`. Give the two halves in one place, so
they cannot drift apart:

```ocaml
import Resource

let table name =
  let acquire = fn () -> let () = create_table! name in name in
  let release = fn n -> drop_table! n in
  Resource.make acquire release
```

### A bracket does not hide what it costs

The effects of the acquire and the release are part of the type of the
resource. `with` folds them into the signature around it. A body that does
nothing still reports what it costs to hold the resource:

```ocaml
let f () = with FS.temp_file "wand_" ".txt" as _ -> 1
-- f : Unit -> Int ! {FS.Read, FS.Write, Raise}
```

A bracket makes sure that the release runs. It does not hide the file from
the signature.

---

## Decoders

Data from outside a script has no type: a JSON document, a config file, the
output of a command. A `Decoder a` says how to read an `a` out of it:

```ocaml
import Decode
import JSON

let pod =
  (Decode.map2 (fn n r -> Pod(name = n, restarts = r))
     (Decode.field "name" Decode.string)
     (Decode.field "restarts" Decode.int))

JSON.decode pod (JSON.parse! out)   -- Result String Pod
```

A decoder is a value. To name one reads nothing. You can run the same
decoder against several documents.

### Failure names the field

```text
.items[3].metadata.name: expected String, got Int
.spec.replicas: no such field
```

The path is the point. Read fields one at a time, and a wrong name gives you
a null. The run continues and fails later, somewhere else. A decoder stops at
the field that was wrong, and it names that field.

### The combinators

```ocaml
Decode.int  Decode.float  Decode.string  Decode.bool
Decode.field name inner        -- read one field
Decode.optional name inner     -- read one field that may not be there
Decode.list inner              -- read every element
Decode.dict inner              -- read an object whose keys are data
Decode.nullable inner          -- read a value that may be null
Decode.map f d                 -- change what came back
Decode.map2 f a b              -- read two things and combine them
Decode.and_map d df            -- hand one more decoder to a waiting function
Decode.and_then f d            -- choose what to read next from what was read
Decode.succeed v  Decode.fail msg
Decode.one_of [a, b, ...]      -- the first that works
```

`map2` covers a record with two fields and `map3` a third. For a wider one,
`and_map` reads it as a pipeline, one field per line:

```ocaml
let pod =
  Decode.succeed (fn n r -> Pod(name = n, restarts = r))
  |> Decode.and_map (Decode.field "name" Decode.string)
  |> Decode.and_map (Decode.field "restarts" Decode.int)
```

Start with `succeed` holding a function of as many arguments as there are
fields, then feed it one decoder at a time. A type whose field names are the
document's needs none of this -- [its own decoder](#a-type-is-its-own-decoder)
is derived and reads any width.

Validation goes through `and_then`, which is what chooses a decoder from a
value already read:

```ocaml
let pod =
  (Decode.and_then (fn n ->
     Decode.and_then (fn r ->
       if r < 0 then Decode.fail "restarts cannot be negative"
       else Decode.succeed (Pod(name = n, restarts = r)))
       (Decode.field "restarts" Decode.int))
     (Decode.field "name" Decode.string))
```

If no alternative works, `one_of` reports the complaint of each one. The
decoder does not guess which one you meant.

### A field that may not be there

`Decode.optional` reads a field as an `Option`. A field that is absent, or
written as null, is `None`:

```ocaml
Decode.optional "restarts" Decode.int    -- Decoder (Option Int)

{"restarts": 4}      -- Ok (Some 4)
{}                   -- Ok None
{"restarts": null}   -- Ok None
{"restarts": "many"} -- Error .restarts: expected Int, got String "many"
```

The last line is the point. `optional` says that the field can be missing.
It does not say that the contents can be anything. A field that is there and
does not decode is a failure, as it is under `field`. The obvious substitute,
`one_of [field name inner, succeed None]`, gets this wrong. It turns a renamed
field or a retyped field into `None`, as readily as a missing one. That is the
silent null that this layer replaces.

### Keys that are data, and values that are null

`Decode.field` needs a name that the program knows in advance. Sometimes the
keys are the data, as in a label map or a count for each host. Then
`Decode.dict` reads the object into a `Map`. A failure names the key it was
under:

```ocaml
{"web-01": 3, "db-01": 12}   Decode.dict Decode.int   -- Ok (Map of 2)
{"a": 1, "b": "x"}           Decode.dict Decode.int   -- Error .b: expected Int, got String "x"
```

`Decode.nullable` is the sibling of `optional`, one level down. `optional`
asks whether a field is there. Only a lookup can ask that. `nullable` asks
whether a value is null. An element of a list raises that question:

```ocaml
[1, null, 3]   Decode.list (Decode.nullable Decode.int)   -- Ok [Some 1, None, Some 3]
```

### Domain literals decode as themselves

```ocaml
Decode.path  Decode.duration  Decode.url   Decode.size  Decode.version
Decode.datetime  Decode.ipv4  Decode.cidr  Decode.port
```

`"30s"` in a document lexes as `30s` in a script. So the boundary gives you
the type that the rest of the program uses. You do not convert a `String`
later. Each of the twelve domain types has a decoder.

Each decoder reads what the source could hold, and nothing that the source
would refuse. One rule decides both. `port` shows this best. A script
writes `:8080`, and a document usually holds the bare number. `8080`, `"8080"`
and `":8080"` all read. A port is 0 to 65535, so `65536` and `-1` do not. The
failure gives the rule, not only the refusal:

```text
.port: invalid port :65536: must be 0-65535
```

That rule lives in one place, so a literal, `Port.of_string` and
`IPv4.of_string` all report it the same way, and `Port.of_string` accepts
the same two spellings.

### Text is read only where text is all there is

A backend that carries types -- JSON, TOML, YAML -- gives an `Int` as an
`Int`. It also says when a value is a string, and a string where a number
belongs is wrong input. So `Decode.int`, `Decode.float` and `Decode.bool`
take only a number or a boolean from these backends:

```ocaml
{"restarts": 4}     Decode.int   -- Ok 4
{"restarts": "4"}   Decode.int   -- Error .restarts: expected Int, got String "4"
```

A backend without types gives the text: a CSV cell, a line of output from
`Decode.lines` or `Decode.run`, a flag that `Args` reads. Then `Decode.int`
reads the text as `Int.of_string` reads it. So one decoder serves a document
and the output of a command, and it is as strict as its source allows:

```ocaml
CSV.rows (Decode.field "restarts" Decode.int) "restarts\n4\n"   -- Ok [4]
Decode.run Decode.int " 4 "                                    -- Ok 4
```

A decoder made from a type follows the same rule, so `type Pod(restarts: Int)`
refuses `{"restarts": "4"}`. A type that a document has no value of its own
for -- `Duration`, `Path`, `Version` and the other domain types -- is written
as a string, so its decoder reads a string from every backend. `Port` reads
a number or a string, as [the section above](#domain-literals-decode-as-themselves)
says.

Some documents hold their numbers as strings on purpose. Read one with
`Decode.string` and convert it where it is read, so that the program says
it expects this:

```ocaml
let count_text =
  Decode.string
  |> Decode.and_then (fn s ->
    match Int.of_string s with
    | Ok n -> Decode.succeed n
    | Error why -> Decode.fail why)
```

The reverse never happens in any backend. `Decode.string` does not take a
number and make a string of it. A `string` that accepts anything is the
scrape that this layer replaces:

```ocaml
{"restarts": 4}     Decode.string   -- Error .restarts: expected String, got Int
```

### Running one

Each backend presents what it read in the same shape. So the combinators
above are the whole surface. Only the source of the data changes:

```ocaml
JSON.decode  : Decoder 'a -> JSON   -> Result String 'a
TOML.decode  : Decoder 'a -> TOML   -> Result String 'a
CSV.rows     : Decoder 'a -> String -> Result String (List 'a)
Decode.run : Decoder 'a -> String -> Result String 'a
Decode.lines  : Decoder 'a -> String -> Result String (List 'a)
```

The first row of a CSV names its columns. So you read a row by field name,
as you read any record. Use `CSV.parse` for a file with no header row. For
`Decode.lines`, `$()` removes the trailing newline. So a capture with nothing in
it gives no lines, not one empty line.

`Decode.run` and `Decode.lines` read text, and do not parse JSON. A text has
no fields and no elements, so a decoder that reads an object or a list cannot
read one. Parse JSON text first:

```ocaml
Result.and_then (JSON.decode pod) (JSON.parse line)   -- not Decode.run pod line
```

Where `wand t` can see that the decoder reads an object or a list, the call
is a type error, and `wand t --fix` writes the parse in. A decoder that comes
in as an argument fails when it runs, and the message says the same thing.

A backend that reads one record per row, or per line, first says which
record failed. Then it says what was wrong:

```text
[2].restarts: expected Int, got String "many"
```

### A type is its own decoder

A type with one constructor and named fields already says what its decoder
does. So it has one:

```ocaml
type Pod(name : String, restarts : Int, timeout : Duration)

JSON.decode Pod.decoder (JSON.parse! out)   -- Result String Pod
```

`Pod.decoder : Decoder Pod` reads each field by its own name. Add a field to
the type, and the decoder reads it. There is no second copy to keep in
step.

A field whose type is an `Option` can be absent. Every other field must be
there. The type already says this:

```ocaml
type Job(name : String, owner : Option String)

{"name": "build"}                  -- Ok (Job(name = "build", owner = None))
{"name": "build", "owner": 3}      -- Error .owner: expected String, got Int
```

Fields may hold lists, other derivable types, and the type being defined:

```ocaml
type Node(label : String, children : List Node)
```

A type reached through its module carries its derived members with it:

```ocaml
let Apps = import ./k8s/apps/v1
let Core = import ./k8s/core/v1

JSON.decode Apps.Deployment.decoder doc
JSON.decode Core.Deployment.decoder doc
```

Each reads the type its own module declares. Two modules may name one type
alike, and the qualified form is what says which of them is meant -- both
for the type's own fields and for a field holding another of that module's
types.

A type with parameters takes one decoder for each parameter, in the order
that the type declares them:

```ocaml
type Paged 'a(items : List 'a, total : Int)

Paged.decoder : Decoder 'a -> Decoder (Paged 'a)
Paged.encoder : ('a -> JSON) -> Paged 'a -> JSON

JSON.decode (Paged.decoder Pod.decoder) doc
```

Derivation covers a flat record whose keys are its field names. Write a
decoder by hand for a document with nested keys, with other names, or with
values to validate. Derivation removes the dull decoders, not the interesting
ones. The two mix freely:

```ocaml
Decode.field "items" (Decode.list Pod.decoder)
```

There is a worked example of each in `examples/`:

| | |
|---|---|
| `decode-renamed-keys.wand` | the document's keys are not the type's field names |
| `decode-nested-fields.wand` | the value is nested deeper than the type — mirror the shape, or reach through it |
| `decode-tagged-union.wand` | a `kind` field says which constructor to build |

`T.encoder` comes from the same fields. A type states its shape once, and
both directions follow.

A sum whose constructors hold no value has one more derived member, `T.all`.
It lists every constructor, in the order the type declares them. That is
also the order `List.sort` puts them in:

```ocaml
type Kind = Flaky | Infra | Dependency | Other

Kind.all           -- [Flaky, Infra, Dependency, Other] : List Kind
```

Use it where a list of every value is sent or shown, such as the allowed
answers to a question. A list written by hand misses a constructor that is
added later, and no check finds the gap. A sum with a constructor that holds
a value has no `all`, and the error names that constructor:

```ocaml
type Shape = Circle Int | Dot
Shape.all
-- type 'Shape' has no derived all: constructor 'Circle' holds a value, so a
-- list cannot name every value of the type
```

`T.usage` and `T.parser` come from the same fields. They describe the
command line that reads the type. Neither takes an argument for a type
parameter.

```ocaml
type Opts(host : String, port : Port = :8080, verbose : Bool = false)

Opts.usage         -- "--host <String> [--port :8080] [--verbose]"
Opts.parser        -- CommandLine Opts
Opts.parser.spec   -- {verbose = "switch"}
```

`T.parser` holds the three things reading a command line takes: `spec`,
`reader` and `usage`. `CommandLine` is a built-in type, so a file may take
one apart and may build one. `Args.Parser` is an alias of it, so a file that
imports `Args` can write `Args.Parser Opts`; the two spellings are one type.

Until 0.49.0 `spec` and `reader` were members of their own, and `Args.read`
took them side by side. Nothing said that they had to come from one type,
so one type's account of its flags could meet another type's reader, and
the run reported it as a fault in the arguments. They arrive together now.
Naming either says what to write instead.

`T.usage` prints one flag for each field. A field with a default prints in
brackets and shows the default. An `Option` field prints in brackets and
shows what the flag takes. A `Bool` field prints as a switch with no value
after it. A `Bool` field always prints in brackets, because an absent one
reads as `false`. Every other field is required and shows its type.

`T.parser.reader` is the decoder that reads a command line. `T.decoder`
reads a document. For a type that is all flags, the two are the same.

A type can also describe a whole command line. Such a type has two fields.
One field has a record type and holds the flags. The other field does not
have a record type. It holds what was written without a flag. The reader
maps both fields onto the flat object that `Args` builds.

```ocaml
type Flags(port : Port = :8080, verbose : Bool = false)
type Opts(flags : Flags, host : String)

Args.read Opts.parser (Proc.args ())
Opts.usage   -- "[--port :8080] [--verbose] <host>"
```

`usage` stays a member of its own as well, because `--help` is answered
before a command line is read. Nothing about that line is about parsing.

The types decide which field is which. The names do not. Call both fields
what you like.

The argument field's type says how many arguments there may be. The reader
refuses any other number. The message names the field.

| the field | arguments | usage |
|---|---|---|
| `host : String` | exactly one | `<host>` |
| `host : Option String` | one or none | `[<host>]` |
| `paths : List Path` | any number | `<paths>...` |

The reader reads each argument as its own type. An argument field of type
`Port` refuses `nope` at once.

Two shapes have no reading. The first has two record fields. The second has
no field left for the arguments. The error names the fields that made the
shape ambiguous.

`T.parser.spec` states what the text of a flag cannot state. A `Bool` field is a
`"switch"` and takes no value. A `List` field is `"repeated"` and collects
values instead of replacing them. A field that needs neither statement is
left out. The map is empty when every flag takes one value.

A type with more than one constructor has no command line.

### Sums, aliases and JSON in a document

A document has no tag that says which constructor a value is. So a sum has
a decoder and an encoder only when the value itself says which constructor
it is. Two shapes do that:

```ocaml
-- Every constructor is a word. The document holds the word.
type PullPolicy = Always | Never | IfNotPresent

-- Every constructor holds one value, and no two values are the same kind
-- of JSON value. The document holds the value.
type IntOrString = I Int | S String

type Rollout(maxSurge : IntOrString, pull : PullPolicy)

JSON.stringify (Rollout.encoder Rollout(maxSurge = I 1, pull = Always))
-- {"maxSurge":1,"pull":"Always"}
```

A word that the sum does not have is an error that names the words it has.
When there are more than five, the error gives the count and the first
five, so the word that was received stays easy to see:

```ocaml
-- .pull: expected one of Always, Never, IfNotPresent, got "Sometimes"
-- .stopSignal: expected one of 65 values (SIGABRT, SIGALRM, SIGBUS, SIGCHLD, SIGCLD, …), got "SIGNEW"
```

The kinds are a number (`Int`, `Float`), a string (`String` and the domain
types written as text, such as `Path`, `Duration` and `DateTime`), a boolean,
a list, and an object (a `Map` or a record). A word-only sum is a string.
A `Port` reads from a number or a string, and a `JSON` value can be any
kind, so neither can be the value of a constructor here. Every other sum is
refused, and the error says why:

```ocaml
type Shape = Circle Int | Rect Int Int
Shape.decoder
-- type 'Shape' has no derived decoder: constructor 'Rect' does not hold
-- exactly one value, and a document without a tag holds one

type N = I Int | F Float
N.decoder
-- type 'N' has no derived decoder: constructors 'I' and 'F' both hold a
-- number, so a document cannot say which it is
```

A sum that mixes words and values, or that takes a type parameter, is
refused too. Such a type needs a decoder written with `Decode`.

A field whose type is an alias is read and written as the type the alias
names: with `type Quantity = String`, a `Quantity` field is a string in the
document. A field of type `JSON` holds whatever the document holds there,
unread.

### A field's key in a document

A document can spell a key in a way a field name cannot be: capitalised, as
`Port`, or with `$`, `-` or `.`, as `$ref` or `x-kubernetes-list-type`.
Write the key as a string between the field's name and its type:

```ocaml
type DaemonEndpoint(port "Port": Int)
type Props(ref "$ref": Option String = None, list_type "x-kubernetes-list-type": Option String = None)
```

The derived decoder reads the field from that key, and the derived encoder,
`JSON.of`, `TOML.of` and `YAML.of` write it there. `TOML.decode` and
`YAML.decode` read it too. A field with no key is read and written by its
name, as before.

The key is for documents only. In wand code the field is its name:
`DaemonEndpoint(port = 10250)`, `e.port`, patterns and updates. A command
line is not a document either, so `T.parser` reads the flag by the field's
name: `--port`.

An error names the key, since it describes the document:

```ocaml
JSON.decode DaemonEndpoint.decoder (JSON.parse! `{"port": 1}`)
-- Error(".Port: no such field")
```

Two fields of one constructor cannot read one key, whether the key is
written or is a field's own name:

```ocaml
type A(port "x": Int, x: Int)
-- fields 'port' and 'x' of 'A' both read the key "x" in a document;
-- give one of them another key
```

The key is part of the type's shape: `wand f` keeps it, and the interface
section of `wand.pkg` records it.

### A constructor's own spelling

Some values in documents cannot be wand constructor names, such as `None`,
`*` or `client auth`. Give the constructor a name that wand accepts, and put
the real spelling after it in quotes:

```ocaml
type DnsPolicy = ClusterFirst | Default | None_ "None"
type Operation = All "*" | CREATE
```

wand reads `"None"` as `DnsPolicy.None_`, and writes `DnsPolicy.None_` as
`"None"`. This applies to the derived decoder and encoder, `JSON.of`,
`TOML.of`, `YAML.of`, `TOML.decode`, `YAML.decode`, `CSV.rows` and the values of
command-line flags. In your code you still write `DnsPolicy.None_`, in
patterns too. A constructor with no spelling of its own is spelled as its
name.

An error shows the spellings, because it is about the document:

```ocaml
JSON.decode DnsPolicy.decoder (JSON.parse! `"None_"`)
-- Error("expected one of ClusterFirst, Default, None, got \"None_\"")
```

Only a constructor with no payload can have a spelling. A constructor that
holds a value is written as that value. Two constructors of one type cannot
have the same spelling:

```ocaml
type P = A | B "A"
-- constructors 'A' and 'B' of 'P' have the same spelling "A"; give one of
-- them another spelling
```

`wand f` keeps the spelling, and the interface section of `wand.pkg`
records it.

Nothing else can follow a type declaration on its line. A spelling after a
constructor is the only exception.

### Writing it back out

The same type gives an encoder. It is an ordinary function, not a type of
its own. Encoding cannot fail, so there is nothing to carry:

```ocaml
Pod.encoder : Pod -> JSON

JSON.stringify (Pod.encoder p)
JSON.of_list (List.map Pod.encoder ps)
```

So a script can read a document, change one thing, and write back what it
read:

```ocaml
{"name": "api", "port": 8080, "timeout": "30s", "replicas": 2}   -- in
{"name":"api","port":8080,"timeout":"30s","replicas":4}          -- out
```

A field that holds `None` is left out. It is not written as null. Both read
back as `None`, and a config file is tidier without the empty keys.

### Decoding is pure

The functions that build a decoder carry the empty effect set. So a decoder
cannot read a file, and it cannot run a command. The caller gets the data, and
the signature of the caller says so.

```ocaml
Decode.map2 (fn a b -> let _ = $(echo hi) in a) Decode.int Decode.int
-- type error: the parameter allows {}, but the function given performs
--   Raise, Shell
```

---

## Contracts

A function body can state preconditions and postconditions. wand checks them
during the run. In a postcondition, `result` is bound to the return value:

```ocaml
let half! n =
  requires n % 2 == 0
  ensures result * 2 == n
  n / 2
```

A violated contract raises, reporting the clause that failed:

```ocaml
half! 7   -- precondition failed: n % 2 == 0
```

So a function that carries a contract performs `Raise`, and its name takes
the `!` that every raising function takes. Its callers perform `Raise` too.

Contracts come after the `=` and before the body. You can write several of
each. A broken contract is a bug, not an operation that failed. So state what
must be true. For input that you expect to be wrong, validate it and return a
`Result`.

A clause is an expression, so it can call a function. `result` is a value
like any other and can be an argument:

```ocaml
let shout! s =
  requires String.length s > 0
  ensures String.length result == String.length s + 1
  "%{String.upper s}!"
```

Each clause ends at the end of its line. A clause that runs on is indented
past its keyword, and the body begins at the keyword's own column:

```ocaml
let clamp! lo hi x =
  requires lo <= hi
    && hi - lo < 100
  if x < lo then lo else if x > hi then hi else x
```

`result` has this meaning only inside an `ensures` clause. Everywhere else
it is an ordinary name: `let result = ...`, a parameter, a field and a
pattern can all use it. Inside the clause the return value wins, so a
`result` bound outside the function is not visible there. A parameter of the
same function cannot be called `result` when the function has an `ensures`
clause, because the clause could not reach it:

```ocaml
let h! result =
  ensures result > 0
  result
-- parse error: a parameter is called 'result', and in an `ensures` clause
--   'result' is the value the body returns; rename the parameter
```

`requires` and `ensures` stay reserved. A body can start with a call, so a
contextual `requires` would make `let f x = requires x` mean a contract or a
call, depending on the reader.

---

## Typed holes

`?` stands for an expression that you have not written yet. A program with a
hole typechecks, and it does not run. `wand t` and `wand t -e` report the type
that belongs there:

```console
$ wand t --expr 'List.fold_left ? 0 [1, 2, 3]'
Hole: Int -> Int -> Int ! 'e
```

wand infers the hole from the way you use it. So the type system gives you
the signature to write. It does not only report what is wrong. Use a hole to
sketch a solution and to ask what fills it.

---

## Type definitions

Each type that a definition names must exist. The order of declarations does
not matter. wand collects the types of a file before it reads any of them. So
a field can name a type from further down, and two types can name each
other:

```ocaml
type Pod  = Pod(metadata : Meta, status : Status)
type Meta = Meta(name : String, namespace : String)
type Status = Running | Pending
```

A name that nothing declares is an error. It is not a type of its own:

```ocaml
type Pod = Pod(metadata : Meta, status : Statsu)
-- type error: unknown type 'Statsu' in field 'status' of 'Pod'
--   (did you mean 'Status'?)
```

These names are the built-in types, and a file cannot declare a type of any
of them, whichever form the declaration takes:

`Int`, `Float`, `String`, `Bool`, `Unit`, `Path`, `Glob`, `DateTime`,
`Duration`, `URL`, `IPv4`, `CIDR`, `Port`, `Version`, `Size`, `JSON`, `TOML`,
`YAML`, `Command`, `Connection`, `Process`, `List`, `Map`, `Result`, `Option`,
`Decoder`, `Shared`

A name declares one thing, so a type of a file's own takes a name of its
own: an example ported from bash is a `Ported`, not a `Port`. The error
lists these names too.

A type belongs to the module that declares it. Reach it through that module,
or name it in the import:

```ocaml
import Test
type Run = Run(outcome : Test.TestOutcome)

let {TestOutcome} = import Test
type Run = Run(outcome : TestOutcome)
```

A constructor is reached the same way: `Test.Pass "x"`, or `Pass "x"` after
naming `Pass` in the import. This holds in a pattern too.

Two modules may each declare a type called `Status`. They declare two types.
A file that imports both writes `one.Status` and `two.Status`, and mixing
them is an error that says which is which.

Built-in types are not from a module and need no import: `List`, `Map`,
`Result`, `Option` and the domain types are always in scope.

### Enum-style (no payload)

```ocaml
type Direction = North | South | East | West

let describe d = match d with
| North -> "up"
| South -> "down"
| East  -> "right"
| West  -> "left"
```

### Another name for a type

`type X = <a type>` is an alias: another name for a type that already
exists, rather than a new one.

```ocaml
type Point = (Int, Int)
type Ids   = List Int
type Name  = String
type F     = Int -> Int
type This  = That            -- That declared elsewhere
```

An alias is transparent — the two are one type, interchangeable in both
directions — so it buys a name to read and write, not a distinct type.
Nothing stops a `(width, height)` where a `Point` is meant. For a type the
checker keeps apart, declare a record: `type Point(x : Int, y : Int)`.

A type shows with the alias it was written as, so the name in the source is
the name in the message:

```ocaml
let p : Point = (1, 2)       -- p : Point (= (Int, Int))
```

An alias declares nothing at run time. It also declares no constructor of its
own, but it names whatever its target names. A type with one constructor
names that constructor, so an alias to one builds and matches:

```ocaml
type Conf(port : Port = :8080)
type MyConf = Conf

MyConf(port = :90)                       -- a Conf
match c with | MyConf(port = p) -> p     -- matches one
```

A type with several constructors has no single one to name, so an alias to
one is not a value:

```ocaml
type Shape = Circle Int | Rect Int Int
type S = Shape

S
-- 'S' is a type, not a value
```

An alias takes parameters like any other type, and they are bound to the
arguments at the use site:

```ocaml
type Pair 'a   = ('a, 'a)
type Many 'a   = List 'a
type Either 'a 'b = ('a, 'b)

let p : Pair Int = (1, 2)          -- p : Pair Int (= (Int, Int))
```

Applying one with the wrong number of arguments says so, and an alias's own
`'a` is its own — applying it twice in a definition does not tie the two
uses together.

Whether a lone name after `=` is a constructor or a type is settled after
every declaration has been read. `type Colour = Red` is a variant when no
`Red` type exists and an alias when one does, and a constructor saying its
own type's name — `type Wrap 'a = Wrap 'a` — is always the wrapper form.

### Variants with payloads

```ocaml
type Shape = Circle Int | Rect Int Int

let area s = match s with
| Circle r   -> r * r * 3
| Rect w h   -> w * h
```

Separate positional fields with a space. `Rect Int Int` is two `Int` fields.
Constructor application and function application work the same way, as in
`f x y`. Use parentheses to group the type of one field that needs its own
structure. Do not use them to list several fields:

Parentheses group a tuple. Write several arguments one after the other:
`Rect 3 4`, not `Rect (3, 4)`. So `Some (1, 2)` is `Some` applied to one pair,
in every file.

A field in brackets can come first, with more after it, in a declaration, a
construction and a pattern alike. `Rect (List Int) Int` declares two
fields, `Rect [1, 2] 3` builds one, and `| Rect xs n` matches it. For
`type P = P (Int, Int) Int`, `P (1, 2) 3` is a pair and then `3`, and for
`type R = Rect Shape Int`, the pattern `| Rect (Circle r) h` has two
arguments.

```ocaml
type Wrap = Wrap (List Int)     -- one field, type List Int
type Pair = Pair (Int, Int)     -- one field, tuple type (Int, Int)
type Tagged = Tagged (List Int) String  -- two fields
```

A constructor with positional fields is also a function value. Give it
where a function goes, as `fn x -> Some x` goes: `Stream.filter_map Some`,
`List.map Circle`. It is accepted over a stream that reads a file too, as a
lambda is. A constructor with two fields that gets one argument is a
function of the second: `List.map Rect [1, 2]` is a list of `Int -> Shape`.

A constructor with no fields cannot take the parentheses after it, so they
go to the call around it, as the next argument:

```ocaml
t.eq None (usage row)       -- two arguments: None, and usage row
t.eq (None (usage row))     -- an error: the brackets make it one argument
```

`wand f` keeps each spelling as written. An older `wand f` wrote the first
as the second, and the second then meant the first. `wand t --fix` changes
that form back.

### Constructors that share a name

Two types may have constructors with the same name. Write the type before
the constructor to say which one you mean:

```ocaml
type PullPolicy    = Always | Never | IfNotPresent
type RestartPolicy = Always | OnFailure | Never

let p = PullPolicy.Always
let r = RestartPolicy.Never
```

A bare name that two types in scope share says nothing about which, so it
is an error that gives the spellings that do:

```ocaml
let p = Always
-- 'Always' is a constructor of both 'PullPolicy' and 'RestartPolicy':
-- write 'PullPolicy.Always' or 'RestartPolicy.Always'
```

A `match` arm is the one exception. When the type of the value being matched
is already known, a bare name in an arm means that type's constructor:

```ocaml
let pull_word (p : PullPolicy) = match p with
| Always       -> "always"
| Never        -> "never"
| IfNotPresent -> "if not present"
```

Where the type is not known yet, as in `let f x = match x with | Always ->`
with nothing else that fixes the type of `x`, the arm is refused as an
expression is. Write the type on the arm or on the parameter.

A constructor whose name no other type in scope has stays bare. You can
still write it with its type, as in `Color.Red`, and the meaning is the same.
The type goes after a module's name too: `apps.PullPolicy.Always`, in
construction and in patterns. A module of the same name as a type is read
first.

A document holds the bare name. A derived encoder writes `PullPolicy.Always`
as `"Always"`, and a derived decoder reads it back.

A bare name in a `match` arm breaks when a second type in scope takes the
same name, for example when a module you import adds one. `V-CTOR1` reports
each such arm, so a repository that runs `--strict` can require the type on
every one. `wand t --fix` writes it.

### Named fields

A field can have a name instead of a position. You then give it and read it
by name. A type with one constructor has a shorthand:
`type Point(x : Int, y : Int)` means `type Point = Point(x : Int, y : Int)`.
The shorthand is the canonical form. If the one constructor has the name of
the type, `wand f` writes the long spelling back to the short one.

The type of a named field can be an application, as in `children : List
Node` and `owner : Option String`. It can also be a function, as in
`ok : Bool -> TestOutcome`. Write both without parentheses. The comma or the
closing parenthesis ends the field, so nothing else has to.

A function type written as a parameter keeps its parentheses, because there
they say which type it is. `raises : (Unit -> Int) -> Int` takes one
function; `raises : Unit -> Int -> Int` takes two arguments.

A positional field cannot do either: `Pair Int Int` is two fields, not one
type applied to another, and nothing but the next field ends one.

```ocaml
type Point  (x : Int, y : Int)
type Circle(radius : Int)

let p = Point  (x = 3, y = 4)
let c = Circle(radius = 5)

p.x        -- 3
c.radius   -- 5
```

#### Construction

Name each field, in any order. Give every one of them:

```ocaml
Point(x = 1, y = 2)
Point(y = 2, x = 1)    -- same thing

Point(x = 1)
-- type error: constructor 'Point' is missing field 'y'
```

#### Defaults

A field may declare what it holds when a construction leaves it out:

```ocaml
type Conf(host : String, port : Port = :8080, retries : Int = 3)

Conf(host = "example.com")     -- port :8080, retries 3
Conf(host = "x", port = :9000) -- retries 3
```

A field with no default is still required. Leaving one out is the same type
error as before. Where every field has a default, `Conf()` builds a value
from them.

A default is a value written out. Write a literal, or a constructor applied
to literals, which may be reached through a module, as `Geo.Point(x = 0)`.
wand reads a default with nothing else in scope. A default therefore
holds the same value at every construction that omits the field. It performs
no effect, so a construction declares none. It also prints back as written.
`port : Port = pick ()` is a type error that says this.

A derived decoder reads defaults too. A field that the document does not
carry takes its default. A field that the document carries wins:

```ocaml
JSON.decode Conf.decoder (JSON.parse! `{"host": "a"}`)
-- Ok(Conf("a", :8080, 3))
```

A document writes null where the language has nothing. `Decode.optional`
reads absent and null alike. A default answers for both.

Two types answer for themselves when a document does not carry the key. An
`Option` field reads as `None`. A `Bool` field reads as `false`. Those are
the two types with a word for absent. A default is not needed for either.

Every other field is required. A document without one is an error that names
the field.

A default and an `Option` state different things. They compose. `Option` is
about the value: the value may be nothing. A default is about the writing:
the field may be left out. So `tag : Option String = Some "none"` is a field
you can omit. Omitting it gives `Some "none"`, not `None`.

#### Puns

A field puns when a name of the same spelling already holds its value. A
pattern puns the same way:

```ocaml
let x = 1
let y = 2

Point(x, y)             -- Point(x = 1, y = 2)
Point(x = 8, y)         -- Point(x = 8, y = 2)
```

A pattern names only the fields it takes, and ignores the rest, so a field
list takes no `_`. `ShellResult(stdout, _, code)` is an error that says to
write `ShellResult(stdout, code)`, and `wand t --fix` writes it. A name that
is not a field names the type's fields, or the one that was meant:
`r.exit_code` says `did you mean 'code'?`, and `--fix` writes it.

A pun does not reach one place. A bare name written *before* a named field
is the base of an update. That spelling meant an update first. Write
`Point(y = 9, x)` when you want both a change and a pun. A name that is not
the record gets an error that says so:

```ocaml
let x = 1
Point(x, y = 9)
-- type error: expected Point, got Int -- 'x' here is the record being
--   updated, not a field. Write 'Point(y = ..., x)' to pun it
```

Two or more bare names before a named field cannot be an update, which has
one record, so they pun:

```ocaml
type Fn(name : String, short : String, line : Int)
let name = "read_file"
let short = "read"
Fn(name, short, line = 1)   -- Fn(name = "read_file", short = "read", line = 1)
```

One name alone puns too. `Run(a)` is `Run(a = a)` when `a` is a field of
`Run`. When `B` has one field and the name is not that field, `B(x)` puts `x`
in that field. When the record has more fields and the name is none of them,
the error names the field that is not there:

```ocaml
type Run(a : Int, b : Int = 0)
let a = 1
Run(a)                  -- Run(a = 1, b = 0)

type B(n : Int)
let x = 2
B(x)                    -- B(n = 2)
```

`wand f` keeps one name in brackets as it is written: `Run(a)` stays as it
is, and does not become `Run(a = a)`.

`wand f` writes a construction's puns all or none: every field puns, or every
field carries its name. The update above is a spelling that a mixed one can
be read as, and that is why. A pattern is not written under
that rule, because it has no update form to be confused with.

#### A keyword names a field

A field name is not a name any scope can see. It sits after a `.`, or
before the `:` or `=` that follows it inside a constructor's brackets, and
nothing else can stand in those places. So a word the language has taken
reads as itself there:

```ocaml
type Condition(type : String, status : String, when : String = "now")

let c = Condition(type = "Ready", status = "True")

c.type                              -- "Ready"
Condition(c, type = "Available")   -- an update names one too

match c with
| Condition(type = k) -> k
```

This is what lets a type match the document it was written for. `type` is
the field name in every Kubernetes condition, every JSON Schema node and a
long list of web APIs, so a derived `T.decoder` reads those documents and
`JSON.of` writes the word back out unchanged.

A pun is the one field position this does not reach, since the bare name
binds as well as names:

```ocaml
Condition(type, status = "True")
-- parse error: 'type' is a keyword, so this field cannot take the short
--   form: write 'type = type_'
```

#### Update

A record with the same values but for the fields you name. Put the record
first, then what changes:

```ocaml
let p = Point(x = 1, y = 2)

Point(p, y = 9)          -- Point(x = 1, y = 9)
Point(p, x = 8, y = 9)   -- Point(x = 8, y = 9)
```

The type is named, as it is in a construction. A field not named keeps the
value the record holds. Naming a field twice is a type error.

Braces are a map, so `{p with y = 9}` is a parse error. It answers with
this form, carrying the names you wrote: `T(p, y = ...)`.

#### Pattern matching on named fields

A pattern can name fewer fields than the type has. Name a field to read
it:

```ocaml
let magnitude p =
  match p with
  | Point(x = a, y = b) -> a * a + b * b

let area c =
  let Circle(radius = r) = c in
  r * r

let just_x p = match p with | Point(x = a) -> a
```

A field puns when its name is the name you want for it. A map pattern puns
the same way. `Pod(name, restarts)` binds `name` and `restarts` to those two
fields:

```ocaml
type Pod(name : String, restarts : Int)

let summary p = match p with | Pod(name, restarts) -> "%{name}: %{restarts}"
```

A pun mixes with a field that carries a pattern, in any order. So
`Pod(name, restarts = 0)` matches a pod that has never restarted. It also
binds the name. A name that is not one of the constructor's fields is a type
error. The error names the constructor and the field.

One name alone puns the same way: `Pod(name)` binds the field `name`. When
the record has one field and the name is not that field, the name holds
that field, so `B(x)` binds `x` to the only field of `B`. When the record
has more fields and the name is none of them, the error names the field that
is not there.

#### What a constructor's bracket holds

The bracket after a constructor is read the same with a space before it
and without one. What is in the bracket tells what it is, and the
declaration tells the rest:

| Written | Means |
|---|---|
| `Pod(name = "a")`, `Pod(r, tries = 3)` | named fields: a field list, or an update |
| `Pod(name, tries)`, `Stats()` | for `Pod` with named fields: the fields, punned; `Stats()` names none |
| `Span(a, b)`, `Some(x)`, `Ok()` | for a constructor with no named fields: its payload, `Span (a, b)`, `Some x`, `Ok ()` |
| `Wrap 1`, `Wrap (f x)`, `Some x` | the payload of a constructor with positional fields |
| `Rect 1 2` | two positional fields, for `type Rect = Rect Int Int` |

So `Pod (name = "a")` and `Pod(name = "a")` are one construction, and
`Some (x)` and `Some(x)` are one pattern. A bracket of bare names is the one
form the parser cannot read alone. The declaration can be in another file,
so the bracket is read when the declaration is known: as the fields where
the constructor has named fields, and as the payload where it does not.

A payload that is a tuple of names takes a bracket of its own, because a
bracket of names alone is the form above: `Pair ((a, b))` gives `Pair` the
tuple `(a, b)`. `wand f` writes it that way.

Some spellings are errors whatever the spacing, and each says what to
write. `wand t --fix` writes it:

```ocaml
Red()                   -- type error: 'Red' takes no arguments -- write `Red`,
                        --   with nothing after it
Rect(1, 2)              -- type error: 'Rect' takes 2 arguments, so write
                        --   `Rect a1 a2` rather than `Rect (a1, a2)`
Pod n                   -- type error: 'Pod' has named fields, so a pattern
                        --   names them: Pod(field, ...) or Pod(field = pattern, ...)
```

The same holds in a pattern, a construction and an update, and in a
declaration, where the bracket shows which it is: `type Pod(name: String)`
holds named fields, and `type Wrap = Wrap (List Int)` a positional one, with
a space or without. A constructor with named fields takes no payload, in a
pattern as in a construction: `Pod n` and `Pod (n: Int)` are type errors.
The space matters in one place: a parameter list, where a space separates
two parameters. `fn Pod(name) -> name` is one parameter, and
`fn None (x) -> x` is two. The value printer still shows a value as
`Rect(1, 2)`; that is output, not source.

`wand f` writes a bracket of names after a constructor it knows to be
positional as the payload it is: `Some x`, `Span (a, b)`, `Ok ()`. It knows
`Ok`, `Some` and `Error`, and the constructors the file declares. It writes
every other bracket of names against the name, `Pod(name, tries)`,
`Stats()`, because it can be a field list.

#### Named fields in a type with several constructors

Named fields are not limited to the single-constructor form:

```ocaml
type Node = Leaf(value : Int) | Branch(left : Node, right : Node)
```

Construction and matching work as above. Dot access is narrower. A value of
`Node` is a `Leaf` or a `Branch`, and the access does not know which one. So
you can read a field only when every constructor carries it, at the same
type.

```ocaml
type Sized = Small(x : Int, u : Int) | Large(x : Int, w : Int)

(Large(x = 7, w = 9)).x     -- 7, every constructor has x
```

```ocaml
type Mixed = Counted(x : Int) | Named(y : String)

let v = Named(y = "hi")
v.x
-- type error: field 'x' is not on every constructor of 'Mixed': Named does
--   not have it, so which constructor a value holds decides whether 'x' is
--   there. Match on the constructor instead
```

Match on the constructor to read a field only some of them have.

A pattern that names one constructor of several can fail. A binding that
uses one says so. Over `Circle | Square`, `let area Circle(radius = r) = r`
has the type `Shape -> Int ! {Raise}`, and the name wants a `!`. What decides
this is whether the value could be another constructor. Whether the fields
have names does not matter. A type with one constructor has nothing to
mismatch, so the same binding is total. A `let` reads the same way:
`let Ok v = r in ...` raises where it stands.

---

## Generics

A type definition can take type parameters. Write each one with a leading
quote: `'a`, `'b`. `:t` already prints inferred polymorphic types this way:

```ocaml
type Maybe 'a = Nothing | Just 'a

let describe m = match m with
| Just v  -> "got a value"
| Nothing -> "empty"
```

Separate several parameters with a space. Positional constructor fields work
the same way:

```ocaml
type Pair 'a 'b = Pair 'a 'b
```

Type variables can also appear in ordinary annotations:

```ocaml
let identity : 'a -> 'a = fn x -> x
```

A variable there is a promise: the function works for any type. wand checks
it as it checks the rest of the annotation. Name a variable that the body
cannot keep, and you get a type error. This holds in both directions:

```ocaml
let f : 'a -> 'a = fn x -> x + 1
-- type error: the annotation says 'a, which stands for any type, but the
--   body works only for Int

let g : 'a -> 'b = fn x -> x
-- type error: the annotation says 'b and 'a are separate types, but the
--   body makes them the same
```

An annotation narrower than the body is still correct. `Int -> Int` over the
identity function names no variable, so it promises nothing.

`Option` comes with the standard library. See "Imports" below. The error
type of `Result` is a real type parameter. It is not fixed to `String`. The
common case, `Error "message"`, still infers as `Result String T`. An error
type of your own works the same way:

```ocaml
type ParseError = UnexpectedToken String | UnexpectedEof

let parse s : Result ParseError Int =
  if s == "" then Error UnexpectedEof
  else match Int.of_string s with
  | Ok n    -> Ok n
  | Error _ -> Error (UnexpectedToken s)
```

---

## Type inference

wand infers types without an annotation. The type checker reads the whole
expression, so a name gets the type its uses require.

```ocaml
let identity x = x
identity 42        -- inferred: Int -> Int at this call
identity "hello"   -- inferred: String -> String at this call
```

The type checker catches mismatches:

```ocaml
let add x y = x + y
add 1 "hello"      -- Error: expected Int, got String
```

Types flow through pipelines:

```ocaml
let double x = x * 2
[1, 2, 3] |> List.map double
-- List.map inferred as (Int -> Int) -> List Int -> List Int
```

Recursive types are inferred:

```ocaml
let length []      = 0
let length [_ : t] = 1 + length t
-- inferred: List 'a -> Int
```

Constructor types are checked at construction and match sites:

```ocaml
type Wrap = Wrap Int

Wrap 42        -- ok
Wrap "hello"   -- Error: expected Int, got String

match Wrap 42 with
| Wrap n -> n * 2   -- n inferred as Int
```

---

## Type annotations

You can write any type that the checker infers or prints:

```ocaml
let x : Int = 42

let xs : List Int = [1, 2, 3]

let pair : (Int, Bool) = (1, true)

let f : Int -> Int = fn x -> x + 1
```

Grouping and nesting work the same way in an annotation as in a printed
type:

```ocaml
let g : (Int -> Int) -> Int = fn f -> f 1        -- parens needed for left-nesting
let m : Map (List Int) = {a = [1, 2], b = [3]}   -- parens needed for a compound argument
```

`:t` prints a type in this syntax. So you can paste what you see into an
annotation. This includes the constraints `Num`, `Add`, `Ord` and `Concat`, which are
written on a type variable: `let square : 'a: Num -> 'a = fn x -> x * x`
rebuilds what `:t square` printed. A constraint written bare, without a
variable, is a new one each time, so `Num -> Num` is two variables that the
use sites link; the named form says in the signature what the bare one
leaves to be worked out.

### A type on a parameter

A parameter can carry its type, in parentheses:

```ocaml
let describe (p: Pod) = p.name

let f = fn (p: Pod) -> p.status.restarts
```

Dot access needs a named type. When the definition does not give it, a
use further down the file does, as it does for a tuple element (see
[Tuples](#tuples)): the read waits, and the first use settles it. Until then
the definition has one type in the file, so a use with another type is a
type error.

```ocaml
type Info(name: String, group: String)
type Module(name: String, size: Int)

let names ms = List.map (fn m -> m.name) ms
names [Module(name = "FS", size = 1)]      -- ["FS"]
```

A read that no use settles needs its type written:

```ocaml
let describe p = p.name
-- type error: 'p' needs its type before '.name' can be read:
--             write '(p: Pod)'
```

The message names the annotation to write. Where more than one declared
type has the field it names them all and asks which, and where the value is
not a plain name it says to bind it to one that carries its type. When one
type has the field and the value is a parameter written as a plain name,
`wand t --fix` writes the annotation on the parameter.

A lambda written as an argument is the other case, and it needs no
annotation: the call itself says what the parameter is.

```ocaml
List.filter (fn p -> p.status.restarts > 5) pods

pods |> List.map (fn p -> p.name)
```

A call reads its arguments in written order, and a lambda's body waits
until the rest of them have been read. So `pods` has already said what `p`
is by the time `p.status.restarts` is looked up, whether it stands after
the lambda or arrives from a pipe. A parameter that nothing in the call
pins is still refused, and still takes an annotation.

A lambda given for a field is the same: the field says what the parameter
is, so a record of functions needs no annotation inside it.

```ocaml
let Core = import ./core
let greet = Core.Verb(names = ["greet"], run = fn ctx p -> Core.tell ctx p.rest)
```

The annotation works in each place a pattern does: a `let`, a `fn`, an arm
of a `match`, a `with ... as`, and inside a constructor's payload — which
is where a decoder's result lands:

```ocaml
match JSON.decode Pod.decoder doc with
| Ok (p: Pod) -> p.status.restarts
| Error why   -> 0
```

It also composes with the return annotation:

```ocaml
let describe (p: Pod) : String = p.name
```

The parentheses are part of the syntax. Cons is `::`, so the `:` inside
them is never anything but a type.

The annotation constrains inference; it does not replace it. A body that
contradicts the annotation is a type error, and so is a call that does.

A type variable is refused here:

```ocaml
let f (x: 'a) = x
-- type error: a type variable in a pattern is not shared with the other
--   patterns, so it cannot say what it looks like it says. Write the type
--   of the whole definition instead: let f : 'a -> 'a = ...
```

Each annotation resolves its own names, so `'a` in two parameters would be
two variables, and the reader would have been promised one.

### The three colons

`:` means two things, and position decides which:

```ocaml
let port : Port = :8080     -- annotation, then a port literal
let xs = 1 :: [2, 3]        -- cons is `::`, and takes no `:`
```

- **A port literal** is a `:` directly against a digit: `:80`, `:8080`. The
  shape decides it: no space, and a digit after the colon.
- **A type annotation** is every other `:`. After a binding's name and
  parameters in a `let`: `let x : Int = ...`, `let f a b : Int = ...`.
  Inside the parentheses of a pattern: `(p: Pod)`, `Ok (p: Pod)`. In a type
  definition's named fields.

There is no inline ascription `(e : T)`. Annotate the binding instead.

Cons is `::`, and a `:` gives a name a type. So a `:` between two
expressions, or in a pattern with no type after it, is refused where it
stands and the error names `::`, rather than being read on until the
expression fails somewhere else.

---

## Imports

### Standard library modules

```ocaml
import List
import String
import FS
```

A script that you run with `wand file.wand` must `import` a stdlib module
before it uses one. `List.map` without `import List` fails with an
unbound-name error, although the module comes with wand. The REPL, `-e`,
`wand t` and `wand d` are the exception. They load every
stdlib module for you — every one listed under
[Current standard library](#current-standard-library), and a module added
there is loaded the day it is added.

Every function a file calls comes from a module it imported, with no
exceptions. Printing is `IO.println`, so a file that prints writes
`import IO`. A type and a constructor follow the same rule. The only names in
scope without an import are `Ok`, `Error`, `Some` and `None`, which are
constructors of built-in types and have no module to come from.

Imported names are available under the module prefix:

```ocaml
import List

List.map    (fn x -> x * 2) [1, 2, 3]    -- [2, 4, 6]
List.filter (fn x -> x > 2) [1, 2, 3]    -- [3]
List.length [1, 2, 3]                     -- 3
```

An `import` statement is the keyword and the name, and the line ends there.
Anything else on the line is a parse error. The module is reached through the
name the import binds, on a line of its own:

```ocaml
import List
let Config = import ./config

List.length Config.hosts
```

### User modules

A module is named in upper case, as the standard library's are, so
`Utils.double` reads as `List.map` does. An import by path binds the last
segment of the path. A file named in upper case is imported by its name;
any other is bound to a name with `let`:

```ocaml
import ./Utils                           -- binds Utils
import ./lib/Helpers.wand                -- binds Helpers
let Config = import ./config             -- binds Config
let {parse, encode} = import ./json      -- binds parse and encode
```

`V-MOD1` reports an import that binds a module to a name in lower case, and
gives both fixes: the `let` line, and the file's name in upper case.

The file extension is optional. `./Utils` and `./Utils.wand` mean the
same, and `.wand` is not part of the name. A private module's name starts
with `_`: `import ./_Internal` binds `_Internal`.

macOS and Windows ignore the case of a file's name, and Linux does not. On
the first two, `import ./utils` finds `Utils.wand`, and on Linux it does
not. Write the name as the file is named.

A segment that is not a name is bound with `let`, as in `../` or
`./2fast`. The error gives the line to write:

```ocaml
import ./2fast
-- error: `import ./2fast` has no name to bind, because `2fast`
--        is not a name. Write `let Fast = import ./2fast`
```

A `-` in the segment becomes `_`, so `import ./json-parser` binds
`json_parser`: write `let JsonParser = import ./json-parser`.

Access members via dot notation:

```ocaml
import ./Utils

Utils.my_function 42
Utils.greeting
```

A constructor is reached the same way, and a pattern names it the same
way, as an arm, inside another constructor and as a parameter:

```ocaml
let Doc = import ./doc         -- type Section(title: String, body: String)

match found with
| Some Doc.Section(title) -> title
| None -> ""

List.map (fn Doc.Section(body) -> body) sections
```

### What an import runs

An import evaluates the file's bindings. It does not evaluate the
statements that bind nothing:

```ocaml
-- greet.wand
let greeting = "hello"

IO.println "one"
IO.println "two"
```

```ocaml
-- main.wand
let {greeting} = import ./greet
IO.println greeting
```

```console
$ wand greet.wand
one
two

$ wand main.wand
hello
```

So one file is a module and a script at once. `import` takes the module,
and `wand <file>` runs the script. Most scripting languages run the whole
file on import, and ask you to write a guard around the script half —
Python's `if __name__ == "__main__":` is that guard. wand needs no guard:
a statement that binds nothing is the script, and an import leaves it
alone.

Only the `let` decides this, so a statement moved onto the right of one
starts running on import:

```ocaml
IO.println "four"           -- the script: an import skips it
let noisy = IO.println "four"   -- a binding: an import runs it
```

Keep work that reaches the world in a function, and call it in a statement
that binds nothing. Then a file that imports yours reads your definitions
and runs none of your work:

```ocaml
let deploy! target = (
  FS.mkdir! target;
  FS.write_file! (Path.join target ./v) "1\n"
)

deploy! ./build
```

A binding that computes is fine to leave at the top level. A binding that
reads a file, runs a command or takes a lock is work, and on import it
happens — so the file that writes the import performs it, and its manifest
has to say so:

```ocaml
-- b.wand
uses {Shell(echo)}
let greeting = $(echo hi)

-- a.wand
uses {IO}
let {greeting} = import ./b
-- type error: performs Shell, which the manifest does not allow.
--             The manifest should be: "uses {IO, Shell}"
```

Defining a function performs nothing on import, so a module of functions
imports clean however much its functions do. The effects arrive when
something calls one. They also travel the whole chain: a file that imports
a file that imports one of these performs it too.

### Destructuring imports

Import specific names from a module by naming them in braces:

```ocaml
let {foo = bar}            = import ./Utils   -- bind Utils.foo as bar
let {foo = a, bar = b}     = import ./Utils   -- and Utils.bar as b
```

The name on the left of the `=` belongs to the module. The name on the right
is the name it has here.

Or bind each name under its own name. A map pattern has the same
shorthand:

```ocaml
let {foo, bar} = import ./Utils         -- bind foo and bar
```

Short entries and renamed entries mix freely. A map pattern behaves the same
way.

An uppercase name selects a type or one of its constructors:

```ocaml
let {TestOutcome, Pass, Fail} = import Test
let {Conf = MyConf}           = import ./foo
```

Renaming a type renames its constructor where it has one, so `MyConf(port =
:80)` builds a `Foo.Conf`. A type with several constructors has no single one
to rename, so renaming one of them is refused. Rename the type, or reach the
constructor through the module.

#### What a destructure binds by

Brackets destructure a list. Braces destructure a map or a module. What they
match on differs in each case, and the value on the right decides:

```ocaml
let [a, b]      = [10, 20]         -- a list: by position
let {x = a}     = m                -- a map: by key
let {map}       = import List      -- a module: by name
let {map = m2}  = import List      -- a module: by name, renamed
let {Pass}      = import Test      -- a module: a constructor, by name
```

Only a list pattern is positional. The difference shows when the order
changes. Swap two names in a list pattern, and the bindings swap with them.
Swap them in a module pattern, and nothing moves. There is no order to
follow:

```ocaml
let {filter, map} = import List
map (fn x -> x * 2) [1, 2]     -- [2, 4] — still List.map
```

Only a list can have the wrong length during a run in a way that its type
did not catch. wand checks a module at the import, and a missing name is an error
there.

### Stdlib bound to custom name

```ocaml
let L = import List
L.length [1, 2, 3]    -- 3
```

### Private symbols

Names beginning with `_` are private — they cannot be accessed from outside the module:

```ocaml
-- Utils.wand
let _helper x = x * 2      -- private
let double x = _helper x    -- public, calls private helper
```

```ocaml
import ./Utils
Utils.double 5       -- 10
Utils._helper 5      -- type error: _helper not found in module
```

### One name, one import

Two imports that bind the same name are an error at the second one. The
message names the first, and gives the line that renames the second:

```ocaml
import List
import ./List
-- error: `List` is already bound by `import List` (standard library) on line 1.
--        Rename this one: `let MyList = import ./List`
```

The same holds for an import and a top-level `let` of the same name, in
either order. Two top-level `let`s of one name are not an error; `V-SHADOW1`
reports them.

A top-level import is not a member of the module that writes it. Another file
that imports this one does not see the names it imported.

---

## Packages

A package is the directory tree under a `wand.pkg`. A module that another
package can use is a package whose URL is its name. There is no central
registry: the URL is where the module is, and `git` fetches it.

### Starting a package

```sh
wand p init github.com/you/tool
```

In a clone, `wand p init` with no URL takes it from the remote `origin`:
`git@github.com:you/tool.git` is `github.com/you/tool`. This writes
`wand.pkg` in the current directory. `wand.pkg` is the only
file a package needs. Its top is a record that you can edit; below it,
`wand p` writes two sections, the interface section and the sum section, each opened by a line that starts with
`-- DO NOT EDIT`. A new package has only the record:

```ocaml
{ package = github.com/you/tool
, wand    = 0.85.0
}
```

`wand` is the oldest wand the package works with. A newer wand runs it, up
to the next major: `0.85.0` accepts 0.85.0 up to, not including, 1.0.0, and
`1.2.0` accepts 1.2.0 up to 2.0.0. A run or a check of a file in the package
refuses a wand outside that range, and the error names the field to change.

Do not edit the two sections. If a section cannot be read, every command
stops, and `wand p tidy` writes the sections again. This is true for a
marker line typed wrong, for sections in the wrong order, and for text
after the record that is in no section. `tidy` keeps each sum line that it
can read, so a hash already recorded is still checked. It drops the other
lines and names them. Then run `wand p interface` to write the interface
section from the code.

A sum line with a wrong hash is different. wand cannot know whether the
line or the module changed, so every command stops, `tidy` too. If the
line was changed by hand, restore it from version control, or remove the
line and run `wand p tidy`.

### Importing a module by URL

```ocaml
let Json = import github.com/mjstahl/json            -- json.wand at the module's root
let Decode = import github.com/mjstahl/json/decode   -- decode.wand in the module
```

The scheme is optional here and in `wand.pkg`: a URL without one is
`https`, so `github.com/mjstahl/json` is `https://github.com/mjstahl/json`.
Elsewhere a URL keeps its scheme. A URL import binds its last segment, as a
path import does. The import line
never holds a version; `wand.pkg` does. Add the package, then import it:

```sh
wand p add github.com/mjstahl/json          # its latest release
wand p add github.com/mjstahl/json@1.4.0    # that release
```

`add` finds the repository the URL names, adds a `require` entry, fetches
what the build needs, and writes the sum section. It refuses a package that
is already required at that major, and names the `wand p upgrade` that moves
it.

You can also write the import first and run `wand p tidy`. `tidy` finds the module each URL import names, adds it to `require` at its
latest version, removes an entry that no import uses, fetches what the build
needs, and writes the sum section. With nothing to change, it prints nothing.

```ocaml
{ package = github.com/you/tool
, wand    = 0.85.0
, require =
    [ { path = github.com/mjstahl/json, version = 1.4.0 }
    ]
}
```

The longest `require` path that is a prefix of the import's URL, segment by
segment, names the module. The rest of the URL names a file in it, and the
module's root file is named for the last segment of its path.

A package imports its own files by its own URL too, as a Go module does.
In the package `github.com/you/tool`, `import github.com/you/tool/report`
is `report.wand` at the package's root, read from the directory and never
fetched, and `import github.com/you/tool` is `tool.wand`. So a file that
other packages also write against, such as a template they copy, has one
import line that works in both places. The package needs no `require`
entry for itself, and `wand p tidy` adds none. A `_` directory is the
package's own, so its files are importable this way as by a path. A file
reached by its URL and by a relative path is one module, with the same
types.

An import that `wand.pkg` does not name is an error that tells you to run
`wand p tidy`. Only the `wand p` commands change `wand.pkg`. You can edit it
by hand to pin a version or to use a local copy. The file is data: literals,
records and lists, with no code.

### Fetching, and the sum section

A version is a git tag: `v1.4.0` is version `1.4.0`. A run or `wand t` that
needs a version the cache does not have fetches it: a shallow clone of the
tag into `~/.cache/wand/pkg/<host>/<path>@<version>` (`$XDG_CACHE_HOME` moves
it). The copy has no `.git`, and its files are read-only. `git` does the
HTTPS and uses your git credentials. Fetching a module runs none of its code.
A tag that holds a symbolic link, or a path with a `.` or `..` segment, is
refused.

The language server fetches nothing: opening a file in an editor does not
reach the hosts its `wand.pkg` names. A version the cache does not have is
reported there, and `wand p tidy` in a terminal fetches it.

The sum section of `wand.pkg` holds one line for each version the build
reads, with the hash of its files:

```
-- DO NOT EDIT: sum, written by `wand p`
https://github.com/mjstahl/json 1.4.0 sha256:61af40364bc9249d3e13026c43e429e2763967ff3c0bcc3b24254ebe1082fd05
```

A version that does not match its line is an error, and wand does not fetch
it again. A version with no line is an error that tells you to run
`wand p tidy`.

### Choosing versions

Each package lists the versions it needs. The build reads every `require`
list it reaches and uses, for each module, the highest version that any of
them requires. This is the lowest version that satisfies all of them
(Minimal Version Selection). A newer version is used only when a `wand.pkg`
asks for it:

```sh
wand p upgrade                                      # every dependency, within its major
wand p upgrade github.com/mjstahl/json      # one
wand p upgrade github.com/mjstahl/json@1.4.0  # one, to that version
```

`wand p upgrade`, `wand p add` and `wand p tidy` take only a version that
the installed wand can use. Each version's `wand.pkg` names the lowest wand
it works with (`wand = 0.93.1`), and these commands pass over a version that
needs a newer wand than the one installed. It says which version it passed over and which wand that version
needs, and asking for that version by name is refused with the same words:

```
github.com/mjstahl/json 1.5.0 needs wand 0.94.0 or later, before 1.0.0, and this is wand 0.93.1; keeping 1.4.0
```

So a package can need a newer wand in a fix release: a user whose wand is
older keeps the version they have.

The package that the run or the check starts from decides two things for the
whole build: its `local` fields, and its sum section.

### Major versions

Each major version of a module is a different module, so two majors can be
in one build. Before 1.0, each minor version counts as a major. A `Value`
from json 1.x and a `Value` from json 2.x are different types. When two types
print the same, the error names the module and version of each:

```
expected a `Value` from https://github.com/mjstahl/json 2.1.0, got a `Value` from https://github.com/mjstahl/json 1.4.0
```

`wand p upgrade` does not move a dependency to a new major. Before 1.0 there
is one exception: asked for a version, it moves the entry to that minor in
place, with the same imports. A bare `wand p upgrade` stays in the minor, and
says when a newer one is released:

```
github.com/mjstahl/json 0.3.0 is released. Before 1.0 a new minor can break code, so upgrade stays at 0.2. To move to it, run `wand p upgrade github.com/mjstahl/json@0.3.0`
```

To use two majors
in one package, give one of them a `name`, and import it by that name.
`wand p add github.com/mjstahl/json@2.1.0 --name json2` writes the entry:

```ocaml
{ require =
    [ { path = github.com/mjstahl/json, version = 1.4.0 }
    , { name = json2, path = github.com/mjstahl/json, version = 2.1.0 }
    ]
}
```

```ocaml
let Json = import github.com/mjstahl/json   -- the 1.x entry
let Json2 = import json2                    -- the 2.x entry
```

A package's name is in lower case, so `import json2` is never a standard
library module. Its module is named in upper case, with `let`, as a URL
import's is.

### A local copy

To work on a dependency beside the package that uses it, add a `local` field
to its entry:

```ocaml
{ path = github.com/mjstahl/json, version = 1.4.0, local = ../json }
```

The build reads that directory in place of the cache, and the sum section does not
check it.

### Private modules

A leading `_` is private at every level. A module file (`_parser.wand`) or a
directory (`_internal/`) whose name starts with `_` is private to its package.
Another package that imports it, by URL or by path, gets an error.

### Running a script by URL

A package can ship a script, and a package that requires it runs the script
by its URL:

```sh
wand p add github.com/you/tool
wand github.com/you/tool/cli gen
```

The URL resolves as an import of it would from the current directory: the
package here must require it, `wand.pkg` gives the version, and the copy is
fetched and checked against the sum section. A URL that `wand.pkg` does not
require is an error that names the `wand p add` to run. The package here
stays the one that chooses versions, so the script's own imports resolve
against this build, not against the script's `wand.pkg`.

It is a script run like any other. Its manifest holds, and `--dry-run`,
`--trace`, `--lint`, `--strict` and `--` work as they do for a file.

A command-line argument is a string, so its shape says which it is. A file
that exists is always run as the file. Otherwise, a URL with a scheme, or a
host with a path under it (`github.com/you/tool/cli`), is a URL. A name that
starts with `.`, `/` or `~`, ends in `.wand`, or has no host
(`scripts/deploy`) is a file, and if it is not there, the error says so.

### Releasing a package

The types decide the smallest version change that a release needs. You can
ask for a larger one, and never for a smaller one.

The interface section of `wand.pkg` holds the package's public interface, in the
format that `wand d --index` uses. It comes after the record and before the
sum section:

```
-- DO NOT EDIT: interface, written by `wand p`
version 0.3.1

type digest.Algorithm = Sha256 | Sha512

digest.name : Algorithm -> String
```

It holds every type and every public member of every public module, with
its type, effects and interfaces. A module under a `_` name and a `test_`
file are not in it. A change to the interface shows as a diff in `wand.pkg`,
where a reviewer sees it.

A type writes a type from another module with the path of that module, not
with the name that the file imports it under. A field of type
`MetaV1.LabelSelector` shows as `k8s/meta/v1.LabelSelector`. Thus a rename
of an import does not change the interface.

```sh
wand p interface          # write the interface section; keep its version line
wand p interface --check  # fail when it does not match the code or the latest tag
wand p release           # release with the smallest change the interface needs
wand p release feature   # or name a larger change: breaking, feature or fix
wand p release 1.0.0     # or the version itself
```

`wand p release` compares the interface with the interface section of the last
release tag:

| Change | Interface change |
|---|---|
| breaking | an export or a type is removed, or its type changes, a more general type included |
| breaking | a variant or a field is added to or removed from a type |
| breaking | an effect or an interface is added or removed |
| feature | an export, a type or a public module is added |
| fix | no change to the interface |

The kind of change gives the version:

| Kind | Before 1.0 | From 1.0 |
|---|---|---|
| `breaking` | 0.3.1 → 0.4.0 | 1.2.3 → 2.0.0 |
| `feature` | 0.3.1 → 0.3.2 | 1.2.3 → 1.3.0 |
| `fix` | 0.3.1 → 0.3.2 | 1.2.3 → 1.2.4 |

Before 1.0, each minor version counts as a major (see Major versions), so
only a breaking change moves the minor. The first release is 0.1.0, or 1.0.0
with `wand p release breaking`.

A change in what a function does, with no change to its type, is invisible
to the types: name the kind yourself. A move to 1.0 is a decision about
stability, not a change the types show: write the version,
`wand p release 1.0.0`. A version is refused when it is not after the last
release, or when it is a smaller change than the interface needs. The
command then lists the changes that need more.

A new `wand` line in `wand.pkg` is not a change to the interface, and it
does not make the change larger: `wand p upgrade` keeps a user on an older
wand at the version they have. `wand p release` prints the line, so that
the person who releases sees it.

`major`, `minor` and `patch` are the earlier words for `breaking`, `feature`
and `fix`. They still work, and print the new word.

The working tree must be clean. The command writes the interface section with the new
version, commits it, and tags the commit `v<version>`, so the tag and the
file always agree. It does not push; it prints the command that does.

---

## Current standard library

### Three collections, and where they differ

`List`, `String` and `Stream` are the three things you walk, and they do not
carry the same operations. The gaps are not oversights, so it is worth
knowing which is which before you reach for a name from the wrong one.

| | `List` | `String` | `Stream` |
|---|---|---|---|
| how many | `length` | `length` | `count` |
| first | `head` | — | `take 1`, or `find` |
| last | `head` of `reverse` | — | `last` |
| a piece of it | `take`, `drop` | `slice` | `take`, `drop` |
| backwards | `reverse` | `reverse` | — |
| in order | `sort` | — | — |
| `map`, `filter`, `fold_left` | yes | — | yes |

Three rules explain the whole table.

**A stream is read once, and may not end.** So it counts rather than
measures: `Stream.count` walks the source and `List.length` does not,
and the different name is there to say so. A stream cannot go backwards, so
there is no `reverse` and no `sort`. And `Stream.last` exists precisely
because the list answer, `List.head (List.reverse xs)`, is not available to
it.

**A string is measured in bytes, not elements.** So it slices between two
indices rather than taking and dropping a number of things, and it has no
`head`: the first byte of a character is rarely what anyone wants. To walk
the characters, use `String.bytes` or `String.words` and walk that list.

**A list is in memory and finite.** It is the only one that can be sorted,
the only one that knows its length for free, and the only one you can read
twice without paying twice.

### `List`

```ocaml
map        : ('a -> 'b ! 'e) -> List 'a -> List 'b ! 'e
filter     : ('a -> Bool ! 'e) -> List 'a -> List 'a ! 'e
filter_map : ('a -> Option 'b ! 'e) -> List 'a -> List 'b ! 'e
flat_map   : ('a -> List 'b ! 'e) -> List 'a -> List 'b ! 'e
fold_left  : ('a -> 'b -> 'a ! 'e) -> 'a -> List 'b -> 'a ! 'e
fold_right : ('a -> 'b -> 'b ! 'e) -> List 'a -> 'b -> 'b ! 'e
length     : List 'a -> Int
reverse    : List 'a -> List 'a
head       : List 'a -> Option 'a
head!      : List 'a -> 'a ! {Raise}
tail       : List 'a -> Option (List 'a)
tail!      : List 'a -> List 'a ! {Raise}
empty      : List 'a
empty?     : List 'a -> Bool
any?       : ('a -> Bool ! 'e) -> List 'a -> Bool ! 'e
all?       : ('a -> Bool ! 'e) -> List 'a -> Bool ! 'e
contains?  : 'a -> List 'a -> Bool
find       : ('a -> Bool ! 'e) -> List 'a -> Option 'a ! 'e
zip        : List 'a -> List 'b -> List ('a, 'b)
take       : Int -> List 'a -> List 'a
drop       : Int -> List 'a -> List 'a ! 'e
take_while : ('a -> Bool ! 'e) -> List 'a -> List 'a ! 'e
drop_while : ('a -> Bool ! 'e) -> List 'a -> List 'a ! 'e
each       : ('a -> 'b ! 'e) -> List 'a -> Unit ! 'e
indexed    : List 'a -> List (Int, 'a)
sort       : List 'a -> List 'a
sort_by    : ('a -> 'b ! 'e) -> List 'a -> List 'a ! 'e
smallest_by : Int -> ('a -> 'b ! 'e) -> List 'a -> List 'a ! 'e
greatest_by : Int -> ('a -> 'b ! 'e) -> List 'a -> List 'a ! 'e
unique     : List 'a -> List 'a
tally      : List String -> Map Int
range      : Int -> Int -> List Int
flatten    : List (List 'a) -> List 'a
concat     : List 'a -> List 'a -> List 'a
get        : Int -> List 'a -> Option 'a
get!       : Int -> List 'a -> 'a ! {Raise}
sum        : List ('a: Add) -> Option 'a
max        : List ('a: Ord) -> Option 'a
min        : List ('a: Ord) -> Option 'a
```

`sum`, `max` and `min` start from the first element rather than from a
literal zero. That is what keeps them polymorphic: a `0` would be an `Int`
and would pin the list to `Int`, and [`Add`](#adding-and-add) covers `Size`
and `Duration` too. So a list of file sizes totals to a `Size`.

The `Option` is the price of that, and it is honest. A sum of nothing has no
unit to answer with, and the unit is the very thing the type does not fix.
Supply one where it is known:

```ocaml
List.sum [1KB, 500B]                        -- Some(1500B)
List.sum sizes |> Option.default 0B         -- a Size either way
List.max [1.9.0, 1.10.0]                    -- Some(1.10.0), by precedence
```

`max` and `min` read the value, not the text it was written as, exactly as
[`<`](#comparison-and-ord) does. For the larger of two values rather than of
a list, each ordered type has the same pair: `Int.max`, `Duration.max`, and
so on.

`smallest_by n f xs` gives the n elements with the smallest keys, smallest
first. It gives the same answer as `List.sort_by f xs |> List.take n`, but it
keeps only n elements and does not sort the whole list. `greatest_by n f xs`
gives the n elements with the greatest keys, greatest first. Elements with
equal keys keep their input order:

```ocaml
List.smallest_by 2 String.length ["ccc", "a", "bb", "d"]    -- ["a", "d"]
List.greatest_by 2 String.length ["ccc", "a", "bb", "dd"]   -- ["ccc", "bb"]
```

`each` takes the element, as `map` and `filter` do, and returns `Unit`. Use
it for effects. wand drops what the function returns. So a command that you run
for its effect needs nothing around it, and `$()` gives back stdout whether the
command wrote any or not. Use `indexed` when you want the position:

```ocaml
files |> List.each (fn p -> FS.copy! p (Path.join dest (Path.basename p)))
files |> List.indexed |> List.each (fn (i, p) -> IO.println "%{i}: %{p}")
```

### `String`

```ocaml
length       : String -> Int
empty?       : String -> Bool
upper        : String -> String
lower        : String -> String
trim         : String -> String
trim_left    : String -> String
trim_right   : String -> String
slice        : Int -> Int -> String -> String
split        : String -> String -> List String
contains?    : String -> String -> Bool
starts_with? : String -> String -> Bool
ends_with?   : String -> String -> Bool
replace      : String -> String -> String -> String
repeat       : Int -> String -> String
reverse      : String -> String
truncate     : Int -> String -> String
bytes        : String -> List String
join         : String -> List String -> String
lines        : String -> List String
words        : String -> List String
word         : Int -> String -> Option String
word!        : Int -> String -> String ! {Raise}
max          : String -> String -> String
min          : String -> String -> String
clamp        : String -> String -> String -> String
between?     : String -> String -> String -> Bool
```

`lines` treats a newline as ending a line rather than separating two, so a
trailing newline adds no empty line and text with nothing in it has no
lines. Only the piece after the last newline goes, and only when it is
empty, so a blank line written on purpose is still a line.

```ocaml
String.lines "a\nb\n"      -- ["a", "b"]
String.lines "a\n\nb\n"    -- ["a", "", "b"]
String.lines ""            -- []
```

`Decode.lines` reads the same way, and `$()` strips the trailing newline
before either of them sees it.

`word` reads one of what `words` would return, and follows the same rule: a
run of whitespace separates once, and leading or trailing whitespace adds no
word. It exists because `List.get n (String.words s)` builds every word to
hand back one — a string, a cons cell and a reversal per field — where
`word` walks to `n` and builds only that. On a seven-field log line that is
397ns against 663ns.

Use `words` when you want them all, and `word` when you want one. `field` is
deliberately not the name: in `JSON.field`, `TOML.field`, `Decode.field` and
in a type error about a record, a field is selected by *name*, and this is a
position.


A `String` holds bytes, so `length` and `bytes` count bytes, `upper` and
`lower` convert ASCII only, and `slice` and `reverse` can cut a multi-byte
character in half. `truncate` is the one that will not:
[A `String` is bytes](#a-string-is-bytes) says which functions are safe on
any input and why the model is the right one.

A type reads itself from text with `of_string`, and writes itself as text
with `to_string`, in its own module: `Int.of_string` and `Int.to_string`,
`Bool`, `Duration`, `Port` and the others. This module has no conversion of
its own. `to_string` gives the text that `"%{x}"` gives, and `of_string`
reads that text back to the same value. Each `of_string` reads a value as a
script writes it, and returns a `Result` that names the rule the text broke:

```ocaml
Duration.of_string "30s"      -- Ok 30s
IPv4.of_string "256.0.0.1"    -- Error (invalid IPv4 address: each octet must be 0–255)
Port.of_string ":99999"       -- Error (invalid port :99999: must be 0-65535)
```

`Port.of_string` also takes the bare number. `"8080"` and `":8080"` both
read. That is what an environment variable, a config file or a flag holds.
`Decode.port` accepts both for the same reason.

Each fallible one has a raising sibling, as every fallible function does. The
`!` answers with the value and raises the reason the plain name would have
returned, so `try` gives that `Result` back:

```ocaml
Port.of_string! ":8080"       -- :8080
Port.of_string! ":99999"      -- raises: invalid port :99999: must be 0-65535
try (Port.of_string! ":99999")  -- Error (invalid port :99999: must be 0-65535)
```

`Path.of_string` has none, because it cannot fail: any text is a path.

### `Regex`

```ocaml
compile     : String -> Result String Regex
compile!    : String -> Regex ! {Raise}
match?      : Regex -> String -> Bool
capture     : Regex -> String -> Option (List String)
replace     : Regex -> String -> String -> String
replace_all : Regex -> String -> String -> String
replace_with     : Regex -> (List String -> String ! 'e) -> String -> String ! 'e
replace_all_with : Regex -> (List String -> String ! 'e) -> String -> String ! 'e
split       : Regex -> String -> List String
match_all   : Regex -> String -> List String
```

`replace` and `replace_all` put their replacement in as written: a `$` in it
is a `$`. To build the replacement from the match, `replace_with` and
`replace_all_with` take a function, and give it what `capture` gives -- the
whole match, then each group:

```ocaml
Regex.replace_all_with r/(\w+)@(\w+)/ (fn g ->
  match g with
  | [_, user, host] -> "%{host} at %{user}"
  | _ -> "") "a@b c@d"
-- "b at a d at c"
```

A pattern matches bytes, not characters, so `.` is one byte and `r/^.$/`
does not match `"é"`. See [A `String` is bytes](#a-string-is-bytes).

Matching is a non-backtracking automaton, so the time it takes is the length
of the input and nothing else. `r/^(a+)+$/` against five thousand `a`s is
about 25 ms — the shape that hangs a backtracking engine costs nothing here.

What the pattern does decide is the cost of building it. **A counted repeat
may not exceed 10,000**, because a repeat is expanded where a pattern becomes
a `Regex` — `a{999999999}` is minutes of work and the memory to match, from
the pattern alone. Past the bound, `compile` answers `Error` and a literal
raises. An escaped `\{`, a `{` inside a character class, and a `{` that no
digits follow are literal braces, and none of them counts.

### `Map`

```ocaml
empty     : Map 'a
get       : String -> Map 'a -> Option 'a
get!      : String -> Map 'a -> 'a ! {Raise}
set       : String -> 'a -> Map 'a -> Map 'a
update    : String -> 'a -> ('a -> 'a) -> Map 'a -> Map 'a
delete    : String -> Map 'a -> Map 'a
has?      : String -> Map 'a -> Bool
keys      : Map 'a -> List String
values    : Map 'a -> List 'a
size      : Map 'a -> Int
empty?    : Map 'a -> Bool
to_list   : Map 'a -> List (String, 'a)
of_list   : List (String, 'a) -> Map 'a
merge     : Map 'a -> Map 'a -> Map 'a
map       : ('a -> 'b) -> Map 'a -> Map 'b
filter    : ('a -> Bool) -> Map 'a -> Map 'a
```

A map holds its entries in the order their keys were first added, and every
function that hands them back — `keys`, `values`, `to_list`, and writing one
out — reads them in that order. It is not key order; sort the result when you
want that. Setting a key that is already there replaces its value and leaves
it where it was, so a document read in, edited and written back keeps its
shape.

`set` and `update` are the two ways to write. `set` puts a value under a key
and ignores whatever was there. `update` is for a value that depends on the
old one: `f` is given what is there, or the `'a` argument where the key is
new. Counting is the case it exists for —

```ocaml
Map.update host 0 (fn n -> n + 1) counts
```

— which is a `match` on `Map.get` with a `Some` and a `None` branch written
in one line, with no first count to get wrong. `set` is not `update` with a
function that ignores its argument: that reads backwards, and it is slower,
because `set` applies no function at all.

### `FS`

Each operation that can fail comes as a pair. The plain name returns a
`Result`. The `!` sibling raises. Each one names its file with a `Path`.

```ocaml
read_file    : Path -> Result String String ! {FS.Read}
write_file   : Path -> String -> Result String Unit ! {FS.Write}
write_atomic : Path -> String -> Result String Unit ! {FS.Read, FS.Write}
append       : Path -> String -> Result String Unit ! {FS.Write}
create_file  : Path -> Result String Unit ! {FS.Write}
mkdir        : Path -> Result String Unit ! {FS.Write}
delete       : Path -> Result String Unit ! {FS.Write}
rename       : Path -> Path -> Result String Unit ! {FS.Write}
copy         : Path -> Path -> Result String Unit ! {FS.Write}
copy_tree    : Path -> Path -> Result String Unit ! {FS.Write}
delete_tree  : Path -> Result String Unit ! {FS.Write}
list_dir     : Path -> Result String (List Path) ! {FS.Read}
mtime        : Path -> Result String DateTime ! {FS.Read}
size         : Path -> Result String Size ! {FS.Read}
stream_lines : Path -> Stream {FS.Read, Raise | ..} String
stream_lines_all : List Path -> Stream {FS.Read, Raise | ..} String
write_lines  : Path -> Stream {Raise | ..} String -> Result String Unit ! {FS.Write | 'e}
append_lines : Path -> Stream {Raise | ..} String -> Result String Unit ! {FS.Write | 'e}
write_lines_atomic : Path -> Stream {Raise | ..} String -> Result String Unit ! {FS.Read, FS.Write | 'e}
```

The `!` siblings return the value and carry `Raise`:

```ocaml
read_file!   : Path -> String ! {FS.Read, Raise}
write_file!  : Path -> String -> Unit ! {FS.Write, Raise}
write_atomic! : Path -> String -> Unit ! {FS.Read, FS.Write, Raise}
append!      : Path -> String -> Unit ! {FS.Write, Raise}
create_file! : Path -> Unit ! {FS.Write, Raise}
mkdir!       : Path -> Unit ! {FS.Write, Raise}
delete!      : Path -> Unit ! {FS.Write, Raise}
rename!      : Path -> Path -> Unit ! {FS.Write, Raise}
copy!        : Path -> Path -> Unit ! {FS.Write, Raise}
copy_tree!   : Path -> Path -> Unit ! {FS.Write, Raise}
delete_tree! : Path -> Unit ! {FS.Write, Raise}
list_dir!    : Path -> List Path ! {FS.Read, Raise}
mtime!       : Path -> DateTime ! {FS.Read, Raise}
size!        : Path -> Size ! {FS.Read, Raise}
write_lines!  : Path -> Stream {..} String -> Unit ! {FS.Write, Raise | 'e}
append_lines! : Path -> Stream {..} String -> Unit ! {FS.Write, Raise | 'e}
write_lines_atomic! : Path -> Stream {..} String -> Unit ! {FS.Read, FS.Write, Raise | 'e}
```

Each path from `list_dir` starts with the directory it reads: the entries of
`./d` are `./d/a` and `./d/b`. Use `Path.basename` for the name, or
`Path.relative_to` for the part below the directory.

`stream_lines` reads and `write_lines` writes, so a read-transform-write
loop is two calls and holds one line at a time:

```ocaml
FS.stream_lines /var/log/app.log
|> Stream.filter (fn l -> String.contains? "ERROR" l)
|> FS.write_lines! ./errors.log
```

Each sink opens the file once and writes each element on its own line.
`write_lines` replaces what is there. `append_lines` adds to the end and
makes the file if it is not there. Both are terminal operations: they run
the stream, so they perform what reading the source performs as well as
`FS.Write`. Writing a filtered log with `Stream.each` and `FS.append!`
opens and closes the file once per line.

`stream_lines_all` reads several files as one stream, and opens each one
when the file before it runs out:

```ocaml
FS.glob *.log |> FS.stream_lines_all |> Stream.count
```

`write_atomic` publishes a file rather than filling it. The content goes to
a temporary file in the target's own directory, and that file is renamed
over the target, so another process reading the path gets the whole of the
old contents or the whole of the new ones:

```ocaml
FS.write_atomic! /etc/app/config.toml (TOML.of settings)
```

`write_file` opens the target and truncates it, which leaves a window where
a reader sees a short file. That window is what this closes.

Three details are why it is a function rather than three calls a script
composes, and none of them shows up on the machine where the script is
written:

- The temporary file is **beside the target**. A rename cannot cross a
  filesystem, and the OS temp directory is frequently a different one, so a
  version built on `temp_file` works on a mac and fails on a Linux box where
  `/tmp` is tmpfs.
- An existing target **keeps its mode**. A rename replaces the inode, so
  without this the published file's permissions become the temporary file's
  and a 644 configuration file changes silently on every write. A new file
  is created as `write_file` creates one.
- A symlink is **written through**, not replaced, which is again what
  `write_file` does. Publishing to `/etc/app/config -> config.v3` means the
  file at the end of the link.

Reading the target's mode and resolving the link are stats, which is why
this is the one write that declares `FS.Read` as well as `FS.Write`.

The temporary file is synced before the rename, so a published file is never
a name with nothing behind it. The containing directory is not synced. After
a power loss the publication itself may be missing; what `write_atomic`
promises is that no reader sees half a file, not that the write survives the
machine going down.

`write_file` is not atomic and does not become so. Atomicity costs a rename
and a new inode on every write, and the name is where that is said.

`write_lines_atomic` is the same publication with the content arriving a line
at a time, so a filtered log can be published rather than filled:

```ocaml
FS.stream_lines /var/log/app.log
|> Stream.filter (fn l -> String.contains? "ERROR" l)
|> FS.write_lines_atomic! ./errors.log
```

Everything above about the filesystem, the mode and the symlink holds. What
is its own is the ending. `write_lines` writes into the target, so a source
that fails or a stage that raises leaves the file missing its tail -- the old
contents destroyed and the new ones incomplete. `write_lines_atomic`
publishes only a stream that finished: on a raise the temporary file goes and
the target still holds what it held.

A stream stopped early is not a failure. `Stream.take 3` asked for three
lines and got them, so those three are published.

Questions and lookups cannot fail, so they have no pair:

```ocaml
exists?      : Path -> Bool ! {FS.Read}
file?        : Path -> Bool ! {FS.Read}
dir?         : Path -> Bool ! {FS.Read}
cwd          : Unit -> Path ! {FS.Read}
glob         : Glob -> List Path ! {FS.Read}
glob_in      : Glob -> Path -> List Path ! {FS.Read}
```

```ocaml
temp_file    : String -> String -> Resource {FS.Read, FS.Write, Raise | ..} Path
temp_dir     : String -> Resource {FS.Read, FS.Write, Raise | ..} Path
lock         : Path -> Resource {FS.Write | ..} (Result LockError Path)
lock!        : Path -> Resource {FS.Write, Raise | ..} Path
lock_wait    : Duration -> Path -> Resource {Clock, FS.Write | ..} (Result LockError Path)
lock_wait!   : Duration -> Path -> Resource {Clock, FS.Write, Raise | ..} Path
```

`temp_file prefix suffix` is a resource rather than a plain call, so the
file it creates is removed when the bracket holding it ends:

```ocaml
with FS.temp_file "wand_" ".txt" as p ->
  FS.write_file! p contents
```

The release accepts a file that is already gone. So a body can rename the
file into place and the cleanup still succeeds. For publishing a file, reach
for `write_atomic` rather than building the pattern here: a temp file from
this call is in the OS temp directory, which the rename may not be able to
leave.

`temp_dir prefix` is the same for a directory, and removes it with
everything in it:

```ocaml
with FS.temp_dir "build_" as dir ->
  ...
```

A scratch directory exists to be filled. So the release removes the tree.
The body does not have to empty it first.

`lock` takes an operating-system lock on a file and holds it for as long as
the bracket does. It is the guard for a cron job that must not run twice at
once:

```ocaml
with FS.lock /var/run/deploy.lock as taken ->
  match taken with
  | Ok _ -> deploy ()
  | Error FS.Held -> IO.println "a deploy is already running"
  | Error FS.Denied why -> Proc.die "cannot lock: %{why}"
```

`LockError` is `Held | Denied String`, and the split is the point. `Held` is
another run, which is the guard working, and a script that should stand down
exits 0. `Denied` carries what the OS said about a lock that could not be
asked for at all -- no such directory, no permission -- which is a broken
script and exits 1. Both are failures of the acquire, and a caller that
cannot tell them apart cannot choose an exit code.

`lock!` raises on both, for a script with nothing to say about either:

```ocaml
with FS.lock! /var/run/deploy.lock as _ ->
  deploy ()
```

`lock` never waits. Either the lock is free now or it is not, and "somebody
else has it" is an answer rather than a delay. `lock_wait` is for a script
that would rather queue than stand down -- a deploy behind another deploy,
where the second one still has to happen:

```ocaml
with FS.lock_wait 5min /var/run/deploy.lock as taken ->
  match taken with
  | Ok _ -> deploy ()
  | Error FS.Held -> IO.println "gave up waiting"
  | Error FS.Denied why -> IO.println_err "cannot lock: %{why}"
```

A budget that runs out is `Error Held`, not a case of its own: waiting and
being told no says what being told no at once says. A `Denied` ends the wait
immediately, because a directory that is not there will not appear because a
script kept asking.

The wait is a poll, so the lock is taken within a moment of being freed
rather than the instant it is freed. `flock` has no timeout of its own, and
the alternative -- an alarm signal around a blocking call -- is delivered to
the process rather than to the domain that armed it, so under `Par` it can
land on the wrong worker.

`lock_wait` carries `Clock` because it sleeps, so a script that waits for a
lock says so in its manifest and one that does not, does not.

A wait on a lock the same bracket already holds answers `Held` at once
rather than after the budget. Another worker will release; this will not.

The lock is the kernel's, not a file holding a pid. So it is released when
the process dies, including `kill -9`, which is the property a guard is worth
having for and the one a pid file cannot offer: nothing goes stale, and there
is no policy for breaking a stale lock because there are none.

It guards against other `Par` workers as well as other processes. The lock
belongs to the open file rather than to the process, and each acquire opens
the file for itself, so a second worker conflicts with the first exactly as
another process would. A lock is therefore not re-entrant -- a `with FS.lock`
inside another on the same path is `Held`, which is what any other caller is
told.

The guard is only as good as the filesystem holding the lock file. On a
local filesystem it is exact. On NFS the lock is emulated and is not
dependable, so a lock file shared between machines guards less than it looks
like it does -- keep it on the machine that runs the job.

The lock file is created if it is missing and is **never deleted**. That
looks like a leak and is not. Deleting it is the very race the lock exists to
prevent. Another process can be holding the same name open, and after the
delete the two hold locks on two files with one name. The empty file left
behind costs nothing.

A rehearsal takes the lock for real, unlike every other `FS.Write`.
Withholding it would let a `--dry-run` run beside a real one, which is the
situation being guarded against. A rehearsal that finds the lock held has
told its author something true, and the change it makes to the world is an
empty file.

A rehearsal of `lock_wait` takes the lock and does **not** wait, and says so
in the line it reports. Two rules meet here and point opposite ways: a
rehearsal takes a lock, and a rehearsal withholds a sleep so nobody waits out
a backoff to be told what a script would do. When the lock is free the two
readings agree. They differ only when it is held, which is when waiting costs
the most and says the least -- so a rehearsal reports `Held` and moves on,
and the line says the wait was skipped, so it is not mistaken for a real run
that would have got the lock.

wand creates a file with mode 0644 and a directory with mode 0755. The umask
then applies. `copy` is the exception. A new destination gets the permissions
of the source, so a copied script stays executable and a copy of a private file
stays private. A destination that already exists keeps the permissions it
had.

### `Resource`

```ocaml
make : (Unit -> 'a ! 'e) -> ('a -> Unit ! 'e) -> Resource {..} 'a
```

A resource pairs an acquire with a release. Only `with` runs one. See
[Resource brackets](#resource-brackets).

### `Path`

```ocaml
join           : Path -> Path -> Path
parent         : Path -> Path
basename       : Path -> Path
extension      : Path -> String
with_extension : String -> Path -> Path
absolute?      : Path -> Bool
relative?      : Path -> Bool
normalize      : Path -> Path
to_string      : Path -> String
of_string      : String -> Path
components     : Path -> List String
relative_to    : Path -> Path -> Option Path
relative_to!   : Path -> Path -> Path ! {Raise}
max            : Path -> Path -> Path
min            : Path -> Path -> Path
clamp          : Path -> Path -> Path -> Path
between?       : Path -> Path -> Path -> Bool
```

`basename` returns a `Path`, as `parent` does. A basename is a
relative path of one segment. You usually join it onto a directory next:

```ocaml
FS.copy! p (Path.join dest (Path.basename p))
```

`extension` and `components` return text, because an extension and a list of
segments are not paths. Use `Path.to_string` when the text of a basename is
what you want.

`relative_to dir p` is the path from `dir` to `p`. It is `None` when `p` is
not under `dir`. It compares components, not text, so `./dd/x` is not under
`./d`. It uses the same form as `==`, so `./d`, `d` and `d/` are the same
directory. An absolute path is never under a relative path. A directory
relative to itself is `.`:

```ocaml
Path.relative_to ./d ./d/logs/b.txt   -- Some(logs/b.txt)
Path.relative_to ./d ./dd/x           -- None
Path.relative_to ./d ./d              -- Some(.)
```

### `IO`

```ocaml
print       : 'a -> Unit ! {IO}
println     : 'a -> Unit ! {IO}
print_err   : String -> Unit ! {IO}
println_err : String -> Unit ! {IO}
read_line   : Unit -> Result String String ! {IO}
read_line!  : Unit -> String ! {IO, Raise}
read_all    : Unit -> Result String String ! {IO}
read_all!   : Unit -> String ! {IO, Raise}
flush       : Unit -> Unit ! {IO}
stdin_lines : Unit -> Stream {IO, Raise | ..} String
```

### `Stream`

```ocaml
of_list    : List 'a -> Stream {..} 'a
map        : ('a -> 'b ! 'e) -> Stream {..} 'a -> Stream {..} 'b
filter     : ('a -> Bool ! 'e) -> Stream {..} 'a -> Stream {..} 'a
filter_map : ('a -> Option 'b ! 'e) -> Stream {..} 'a -> Stream {..} 'b
flat_map   : ('a -> List 'b ! 'e) -> Stream {..} 'a -> Stream {..} 'b
take       : Int -> Stream {..} 'a -> Stream {..} 'a
take_while : ('a -> Bool ! 'e) -> Stream {..} 'a -> Stream {..} 'a
drop       : Int -> Stream {..} 'a -> Stream {..} 'a
drop_while : ('a -> Bool ! 'e) -> Stream {..} 'a -> Stream {..} 'a
indexed    : Stream {..} 'a -> Stream {..} (Int, 'a)
scan       : ('a -> 'b -> 'a ! 'e) -> 'a -> Stream {..} 'b -> Stream {..} 'a
chunks     : Int -> Stream {..} 'a -> Stream {..} (List 'a)
unique     : Stream {..} 'a -> Stream {..} 'a
fold_left : ('a -> 'b -> 'a ! 'e) -> 'a -> Stream {..} 'b -> 'a ! 'e
each      : ('a -> 'b ! 'e) -> Stream {..} 'a -> Unit ! 'e
to_list   : Stream {..} 'a -> List 'a ! 'e
count     : Stream {..} 'a -> Int ! 'e
last      : Stream {..} 'a -> Option 'a ! 'e
empty?    : Stream {..} 'a -> Bool ! 'e
any?      : ('a -> Bool ! 'e) -> Stream {..} 'a -> Bool ! 'e
all?      : ('a -> Bool ! 'e) -> Stream {..} 'a -> Bool ! 'e
find      : ('a -> Bool ! 'e) -> Stream {..} 'a -> Option 'a ! 'e
sum       : Stream {..} ('a: Add) -> Option 'a ! 'e
max       : Stream {..} ('a: Ord) -> Option 'a ! 'e
min       : Stream {..} ('a: Ord) -> Option 'a ! 'e
tally     : Stream {..} String -> Map Int ! 'e
smallest_by : Int -> ('a -> 'b ! 'e) -> Stream {..} 'a -> List 'a ! 'e
greatest_by : Int -> ('a -> 'b ! 'e) -> Stream {..} 'a -> List 'a ! 'e
```

Read through a file, and do not read it into memory. A stream describes a
source and its stages. wand reads nothing until a terminal operation runs it:
`fold_left`, `each` or `to_list`. The run opens the source, sends each line
through the stages, and closes the source on the way out, however the run
ends. A stream describes, as a `Resource` does. It is never the open thing. So
you can name it, pass it, send it to `Par`, and fold it twice.

```ocaml
FS.stream_lines /var/log/app.log
|> Stream.filter (fn l -> String.contains? "ERROR" l)
|> Stream.fold_left (fn n _ -> n + 1) 0
```

`take n` stops the read after n elements. The memory and the reading are
both bounded. `to_list` reads everything. Its name says so.

`smallest_by n f` and `greatest_by n f` read everything and keep n: the n
elements whose keys come first, or last, in wand's order. The memory is
bounded by n, so the twenty slowest requests in a large log need no
`to_list` and no sort. Elements with equal keys keep their order in the
stream.

```ocaml
FS.stream_lines /var/log/app.log
|> Stream.greatest_by 20 ms
```

`take_while` is the same gate with a predicate: it stops at the first
element the predicate refuses. `drop` and `drop_while` skip from the front,
and the skipped elements are still read — a stream cannot arrive at the
tenth line without passing the nine before it.

`filter_map` maps and filters in one step. A line that does not parse
answers `None` and does not reach the fold, which is how a stream handles a
bad line. There is no `Stream.map_ok` family: this and a `Result` in the
accumulator cover it.

`flat_map` is the one stage that emits more than it is given. A line that
holds several records is ordinary in a log.

`indexed` pairs each element with its position from zero. `scan` is a
running `fold_left`: each element answers with the accumulator after it, and
the starting value is not emitted, because a stage answers about an element
and there is none before the first.

`chunks n` groups elements into lists of n, and the last group holds what is
left. Batching a write is the case for it: a thousand rows per request
rather than one, without holding the file.

**`unique` holds every distinct element it has seen.** On a source without
an end that is memory without an end. Its cost is the number of different
elements, not the number of elements. It is here for the same reason
`to_list` is, and the cost is said out loud for the same reason.

There is no `zip` and no `concat`. Two streams advanced in step is array
code rather than log reading, and the concatenation people want is several
files read as one, which `FS.stream_lines_all` does at the source.

Everything below `to_list` in that list is a terminal operation too, so each
one runs the stream. They divide by how much of the source they need.

`count`, `last`, `sum`, `max` and `min` read all of it. **`count` is not
called `length`.** `List.length` sounds free and this is not: counting reads
the whole source, and counting twice reads it twice. The different word is
the warning. `sum`, `max` and `min` answer an `Option` and start from the
first element, for the same reason [`List.sum`](#list) does.

`empty?`, `any?`, `all?` and `find` stop as soon as the answer is settled.
`any?` reads to the first element that matches, `all?` to the first that does
not, and `empty?` reads one element. So a match near the head of a 10GB log
costs the head of that log:

```ocaml
FS.stream_lines /var/log/app.log
|> Stream.any? (fn l -> String.contains? "PANIC" l)
```

Every name here that `List` also has keeps the `List` spelling, because the
answer really is the same one. Only `count` differs, and only because the
cost does.

**Each terminal operation reads the source again.** Fold a stream twice, and
wand opens and reads the file twice. Each read sees the file as it is then.
Each `Par` worker reads for itself. A traversal is not free, and it is not a
snapshot. What you know about `List` does not transfer. `IO.stdin_lines` is the
one source that cannot run twice. A second read of the real stdin raises.

A source that can fail puts `Raise` in the effect set of the stream. The
failure appears at the terminal operation, where the open happens. So put `try`
around the terminal call. There are no `!` siblings here. No `Stream` function
adds a raise of its own, so none earns a bang.

A read performs one effect for each open. `FS.read_file` works at the same
level. So a fold traces as one line, and a test mocks the whole file.
`Test.with_lines path lines thunk` answers each `FS.stream_lines` for `path`
with `lines`. Any other path streams as empty.

#### Streaming a command

`Shell.stream` is the fourth source. `FS.stream_lines` reads a file,
`FS.stream_lines_all` reads several as one, `IO.stdin_lines` reads the
program's own input, and this one reads a subprocess as it writes:

```ocaml
Shell.stream $*(tail -f /var/log/app.log)
|> Stream.filter (fn l -> String.contains? "ERROR" l)
|> Stream.take 10
|> Stream.to_list
```

`$()` cannot do that. It reads to the end before it answers, so
`$(tail -f app.log)` accumulates forever and returns never — and the same is
true of `kubectl logs -f`, of `journalctl -f`, and of any command that
watches rather than reports. The only bound before this was
`Shell.timeout`, which kills the command and hands back an `Error`: it stops
the hang, and it does not give you the lines. A stream pulls one line at a
time, so the memory is one line and a `take` stops the pulling.

Four things to know:

- **Stopping the read stops the command.** It is sent SIGTERM, then SIGKILL
  five seconds later. wand signals the command it started and nothing below
  it, so `sh -c "tail -f x"` leaves the `tail` behind — the same caveat
  `Shell.timeout` carries.
- **An early stop is not a failure.** A stream read to the end raises on a
  non-zero exit, as `$()` does. A stream that stopped early ignores the exit
  status, because the command ended when wand ended it.
- **Lines may arrive in gulps.** Many commands write in 4KB blocks when
  stdout is a pipe rather than a terminal, and `grep` is the one everybody
  hits. Nothing in wand is wrong when that happens. Ask the command for line
  buffering where it has a flag (`grep --line-buffered`), or wrap it:
  `$*(stdbuf -oL some-command)`.
- **Folding twice runs the command twice.** This is the rule for every
  stream, restated because re-reading a file is cheap and repeatable while
  re-running a command is neither.
- **`Shell.timeout` does not bound a stream.** Its deadline is on a command
  that runs to completion and hands back its output; a stream hands back
  lines as they come and ends when the reading ends. Bound a stream with
  `Stream.take`, which is the bound that fits the shape.

A stream with no `take` over a command that never ends never finishes. That
is `while true` written in another shape, and no type says so.

### `DateTime`

```ocaml
year        : DateTime -> Int
month       : DateTime -> Int
day         : DateTime -> Int
hour        : DateTime -> Int
minute      : DateTime -> Int
second      : DateTime -> Int
weekday     : DateTime -> Int
day_start   : DateTime -> DateTime
on          : Int -> Int -> Int -> Result String DateTime
on!         : Int -> Int -> Int -> DateTime ! {Raise}
date_string : DateTime -> String
time_string : DateTime -> String
of_string   : String -> Result String DateTime
of_string!  : String -> DateTime ! {Raise}
to_string   : DateTime -> String
max         : DateTime -> DateTime -> DateTime
min         : DateTime -> DateTime -> DateTime
clamp       : DateTime -> DateTime -> DateTime -> DateTime
between?    : DateTime -> DateTime -> DateTime -> Bool
```

There is one instant type and one resolution, the second. `2024-01-15` is a
spelling of `2024-01-15T00:00:00Z`, so a day and an instant are one value
written two ways, and a `Duration` moves either by the same amount. A value
prints in full, and `to_string` gives that text; `date_string` is how the
short form is written.

Nothing here reads a clock — `Clock.now` does, and this module takes what it
answers apart:

```ocaml
Clock.now () |> DateTime.day_start            -- today at midnight
```

`weekday` is ISO 8601: Monday is 1 and Sunday is 7. A number rather than a
variant, because it sorts and compares.

`on` builds one from numbers, and `of_string` from text. `on` answers a
`Result` because `2026 2 30` is not a day. A time of day goes on top as a `Duration`, since a `Duration`
already moves an instant:

```ocaml
DateTime.on! 2026 8 22 + 14h + 30min          -- 2026-08-22T14:30:00Z
```

That needs no rule for what `at 25 0 0` would mean: adding 25 hours to a
midnight is the next day at one.

`date_string` is the stamped-name case, which is why there is no format
string:

```ocaml
let name = "backup-%{DateTime.date_string (Clock.now ())}.tar.gz"
```

Every instant is UTC. A local reading would make one script answer
differently on two machines, and the timezone database is not going in the
binary. There is no calendar arithmetic: a month is not a fixed length, so
it is not a `Duration`.

### `Clock`

```ocaml
sleep : Duration -> Unit ! {Clock}
now   : Unit -> DateTime ! {Clock}
timed : (Unit -> 'a ! 'e) -> (Duration, 'a) ! {Clock | 'e}
every : Duration -> (Unit -> 'a ! {Clock | 'e}) -> 'b ! {Clock | 'e}
```

Waits for at least the duration given. It is a floor, not a promise: a
loaded machine, a busy worker or an interrupt window each make it longer.

```ocaml
import Clock

let () = Clock.sleep 30s
```

A zero or a negative duration returns at once, and still performs the
effect. So a trace sees it, and a handler that supplies a clock is not
stepped around by a value that happens to be zero.

Ctrl-C during a sleep takes effect at once.

`now` answers the current instant in UTC. There is no local form: a local
reading would make one script answer differently on two machines, and a
wall clock a human reads is `$(date)`.

A `Duration` moves an instant, and two instants subtract to the length
between them:

```ocaml
Clock.now () - FS.mtime! log > 30d     -- older than thirty days
Clock.now () + 1h                      -- an hour from now
FS.mtime! b - FS.mtime! a              -- how much later b was written
```

Two instants do not add, and a `Duration` does not subtract an instant.
Both are type errors that name the form to write. A difference floors at
zero, as every `Duration` subtraction does, so a file stamped in the future
reads as no age rather than a negative one. An instant carries whole
seconds, so a duration below a second moves it nowhere.

`timed` runs a thunk and answers with how long it took, beside what it
returned:

```ocaml
let (took, report) = Clock.timed (fn () -> build ())
```

It is the only way wand measures a length of time. Two readings of `now`
subtract to something a clock step can spoil, so `timed` reads a clock that
no correction moves. Time while the machine is suspended counts, because a
laptop that slept for seven hours did take seven hours. `V-CLOCK1` names
`timed` when a subtraction has `now` on both sides.

A virtual clock does not shorten it. `Test.with_clock` makes the sleeps
inside cost nothing, and `timed` then reports the real time taken, which is
almost none. The virtual total is what `with_clock` itself answers.

Under a handler the clock is whatever the handler says. `Test.with_clock`
supplies one that costs no time, so a test of an hour of backoff runs in
microseconds:

```ocaml
let (elapsed, result) = Test.with_clock (fn () -> retry fetch)
```


`every` runs a function every period, forever, starting at once. It is for
work beside a service, as a branch of `Par.all!`:

```ocaml
Par.all! [
  fn () -> HTTP.serve :8080 256 (handle state),
  fn () -> Clock.every 1h (fn () -> refresh state)
]
```

Runs do not overlap. The ticks are counted from the first run, and a run
that takes longer than the period skips the ticks it missed instead of
making the next runs catch up. A run that raises ends `every` with that
failure, so a service that cannot refresh stops instead of going quiet. To
go on after a failed run, catch it in the function with `try`.

### `Random`

```ocaml
seed    : Int -> Unit ! {Random}
int     : Int -> Int -> Int ! {Random}
float   : Unit -> Float ! {Random}
chance? : Float -> Bool ! {Random}
choose  : List 'a -> Option 'a ! {Random}
shuffle : List 'a -> List 'a ! {Random}
hex     : Int -> String ! {Random}
```

Every draw performs `Random`, for the same reason `Clock.now` performs
`Clock`: nothing in the type says that two identical calls give two
different answers, so the manifest does.

```ocaml
uses {Random}

import Duration
import Random

let roll = Random.int 1 6                  -- both ends included
let host = Random.choose pool              -- Option, because a list can be empty
let order = Random.shuffle tests
let wait = 1s + Duration.seconds (Random.int 0 30)
```

`seed` pins what the run draws, and a run that pins nothing starts from the
environment. So a script is reproducible when it says it is:

```ocaml
Random.seed 42
```

Call it once, at the top. A seed set in the middle pins the rest of the run
and leaves what came before it unpinned, which is the shape that looks
reproducible in a test and is not. The sequence a seed produces is stable
for a build, not across builds — it is what a test needs, not a format, so
nothing should store a seed expecting to draw the same values from it a
year later.

`int` includes both ends, because a die has six faces and `Random.int 1 6`
should roll one. A range given backwards is read forwards, so `Random.int 6
1` is the same six faces rather than an empty range that silently answers
the same number every time.

`chance?` takes the odds rather than fixing them at a half, which is what
the call sites want — a retry that jitters, a sample that keeps one row in
a hundred, a fault injected rarely. `0.0` is never and `1.0` is always, and
both are exact.

Nothing here raises. A draw from an empty list answers `None`, `shuffle []`
is `[]`, and `hex 0` is `""` — an empty range is a question about the
argument, and the caller already has it.

`hex` is for temporary paths, run identifiers and cache keys, where a
collision is an inconvenience. It is not for anything a secret rests on:
the generator behind it is fast and predictable from its own output, which
is the opposite of what a token needs.

A handler answers draws directly, which is how a test fixes what a shuffle
does without pinning a seed and hoping:

```ocaml
handle thunk () with
| Random!int _ k -> k 0        -- every draw takes the first thing offered
| Random!float _ k -> k 0.5
| Random!seed  _ k -> k ()
```

All three, because an effect is discharged only when every operation
carrying it is handled — see [What a handler
discharges](#what-a-handler-discharges). Answering `below` alone still fixes
the draws it covers; it just leaves `Random` on the signature.

### `Proc`

```ocaml
exit : Int -> 'a ! {Proc}
args : Unit -> List String
pid  : Unit -> Int
```

`Proc.exit` ends the program with the code you give. On the way out it runs
the cleanup of each `with` that still holds something. Its result type is
whatever the caller needs, because nothing follows it:

```ocaml
if broken? then Proc.exit 1 else continue! ()
```

`args` gives the arguments of the script, without the program name.
`wand deploy.wand --port 8080` gives `["--port", "8080"]`. See
[`Args`](#args) to read them with a decoder. `pid` gives the process id the
operating system assigned.

Neither carries an effect. Both are handed to the process before it starts
and never change, so reading either reaches nothing and answers the same
twice — see [What earns a label](#what-earns-a-label). A `Par` worker runs
in wand's own process rather than a second one, so every branch reads one
pid.

### `Net`

```ocaml
listen    : Port -> Stream {Net.Listen, Raise | ..} Connection
listen_on : IPv4 -> Port -> Stream {Net.Listen, Raise | ..} Connection
read_line : Connection -> Option String ! {Net.Listen}
read      : Int -> Connection -> String ! {Net.Listen}
write     : String -> Connection -> Result String Unit ! {Net.Listen}
write!    : String -> Connection -> Unit ! {Net.Listen, Raise}
peer      : Connection -> String
```

Listening on a port, and reading and writing the connections it accepts.
`listen` is a stream of connections, and nothing listens until a
terminal operation reads it. `Par.each_stream` is the one that serves: it
gives each connection to a function, side by side, and closes it when that
function ends.

```ocaml
uses {Net.Listen(:9000)}

let echo! conn =
  match Net.read_line conn with
  | Some line -> Net.write! "%{line}\n" conn
  | None -> ()

Net.listen :9000 |> Par.each_stream 64 echo!
```

`listen` takes every interface the machine has, so other machines can
connect. `listen_on` takes one address: `Net.listen_on 127.0.0.1 :9000`
serves this machine and no other.

`read_line` answers the next line without its line ending, and `None` once
the other end has finished. `read n` answers up to `n` bytes, waiting for
some if none has arrived. `write` answers `Error` when the text cannot go,
most often because the other end has closed. `peer` says where the
connection came from, as `203.0.113.7:51234`.

A connection ends when it breaks one of two limits: a line longer than 1MB,
or 60 seconds in which it sends nothing (for a read) or takes nothing (for a
write). A read then answers as if the other end had finished, and a write
answers `Error`, so a client cannot hold a worker or the server's memory
without end.

A port another process holds, or one below 1024 without the privilege for
it, raises when the read begins. The effects are `Net.Listen`; see
[Naming the ports](#naming-the-ports-netlisten8080).

#### Serving with no socket, in a test

A handler can serve whole connections with no port and no client. It answers
`Net!listen` with a list, and each element is one connection. A handler
for `Net!read_line` and one for `Net!write` then give each connection its
input and keep what it was sent. The element is what the handler sees as
the connection, so `"%{conn}"` tells the connections apart:

```ocaml
-- `scripts` maps a connection's name to the lines it sends.
let served! scripts =
  with Shared.make scripts as input ->
  with Shared.make Map.empty as out -> (
    handle Net.listen :4000 |> Par.each_stream 8 echo! with
    | Net!listen _ k -> k (Map.keys scripts)
    | Net!read_line conn k -> (
      let name = "%{conn}";
      match Map.get name (Shared.get input) with
      | Some [l :: rest] -> (Shared.update input (Map.set name rest); k (Some l))
      | _ -> k None
    )
    | Net!write (conn, text) k -> (
      Shared.update out (Map.update "%{conn}" [] (fn o -> List.concat o [text]));
      k (Ok ())
    );
    Shared.get out
  )

served! (Map.of_list [("ann", ["hi"]), ("bo", ["yo", "bye"])])
-- {ann = ["hi!"], bo = ["yo!", "bye!"]} for a server that echoes with a "!"
```

`test/wand/test_net_handler.wand` is this, whole.

Every fiber the server starts is inside the handler, so both sides of a
session that reads and writes at once are answered. The connections are
not real, so `peer` does not answer for them; the name the handler gave is
the name to use.

### `HTTP`

```ocaml
request  : HTTPRequest -> Result String HTTPResponse ! {Net}
request! : HTTPRequest -> HTTPResponse ! {Net, Raise}
get      : URL -> Result String HTTPResponse ! {Net}
get!     : URL -> HTTPResponse ! {Net, Raise}
post     : URL -> String -> Result String HTTPResponse ! {Net}
post!    : URL -> String -> HTTPResponse ! {Net, Raise}
download  : URL -> Path -> Result String Unit ! {FS.Write, Net}
download! : URL -> Path -> Unit ! {FS.Write, Net, Raise}
upload   : URL -> Path -> Result String HTTPResponse ! {FS.Read, Net}
upload!  : URL -> Path -> HTTPResponse ! {FS.Read, Net, Raise}
ok?      : HTTPResponse -> Bool
header      : String -> HTTPResponse -> Option String
decode   : Decoder 'a -> HTTPResponse -> Result String 'a
serve!   : Server -> (Incoming -> HTTPResponse ! {Clock, Raise | 'e}) -> Unit ! {Clock, Net.Listen, Raise | 'e}
reply       : Int -> String -> HTTPResponse
incoming    : HTTPMethod -> String -> Incoming
segments    : Incoming -> List String
```

`HTTPRequest`, `HTTPResponse` and `HTTPMethod` are built in, so the types
need no import and no module prefix. `HTTP.Request`, `HTTP.Response` and
`HTTP.Method` are aliases of the three, so a file that already imports `HTTP`
can write the short name; the two spellings are one type, and a value built
one way annotates, matches and passes the other. Signatures print the
built-in name.

```ocaml
type HTTP.Method = HTTP.GET | HTTP.POST | HTTP.PUT
                 | HTTP.PATCH | HTTP.DELETE | HTTP.HEAD
```

A method is written with its module. `GET` and `POST` are HTTP's words
rather than the language's, so they are reached through `HTTP` the way any
other module's constructors are -- in an expression and in a pattern alike.
Bare `POST` names nothing, and says to write `HTTP.POST`.

`HTTPRequest` has one field with no default and five with one:

| field | type | default |
|---|---|---|
| `url` | `URL` | — |
| `method` | `HTTP.Method` | `HTTP.GET` |
| `headers` | `Map String` | `{}` |
| `body` | `String` | `""` |
| `timeout` | `Duration` | `30s` |
| `redirects` | `Int` | `5` |

`HTTPResponse` has three, and no defaults: `status` is an `Int`, `headers` a
`Map String`, and `body` a `String`.

Every field but the URL has a default, so a request is written by naming
what differs, and record update gives the chaining a builder gives
elsewhere:

```ocaml
let base = HTTPRequest(url = api, headers = {authorization = "Bearer %{tok}"})
let slow = HTTPRequest(base, timeout = 2min)
```

**A 404 is not an `Error`.** The exchange succeeded and the server said no.
`Error` is for the transport failing — a name that does not resolve, a
connection refused, a timeout. This is `$()` and `$?()` again: `HTTP.get`
answers with a `Response` whatever the status, and `HTTP.get!` raises on a
non-2xx. `HTTP.ok?` is `Shell.ok?` for a status code.

**A body is a `String`, never transcoded.** A wand `String` is a byte
string, so the bytes of a compressed response survive being held in one.
What does not survive is describing them: `String.length` counts bytes, and
`String.slice` will cut a character in half. That is not why binary goes to
disk through `download` — `download` exists because a 2GB artifact should
never become a value at all. It streams, and that is load-bearing rather
than a convenience.

`upload` reads its file rather than streaming it, which is why it declares
`FS.Read` and `download` declares `FS.Write`. A body that will not fit in
memory has no answer yet.

`decode` reads a body as one value, the way `Decode.run` reads any text.
There is no `get_json`: the reading happens in one place, with a message
that says what was wrong, rather than a chain of scrapes that each assume
the last one worked.

Header names are lowercased, because they are case-insensitive on the wire
and a `Map` is not. `header` answers the last value of a name, so a
response that repeats one — `set-cookie` is the case that matters — keeps
only the last value.

**A header obeys one rule, sent or answered.** Its name is an RFC 7230
token — one or more letters, digits and ``!#$%&'*+-.^_`|~`` — and its value
holds no CR, LF or NUL. A request that breaks the rule does not start.
Then `request!` raises and `request` answers `Error`, with a message that
names the header. A line break in a value would add headers of its own, and
a name that starts with `@` would make `curl` send a local file as headers.

`timeout` is a field rather than a wrapper, unlike `Shell.timeout` and
`Par.timeout`. A wrapper cannot differ per request inside a `Par.map` over a
list of URLs, which is the case that wants a timeout most, and a field is
visible at the call site where the reviewer is reading.

#### Serving

`serve!` answers HTTP on a port. A handler is a plain function from an
`HTTP.Incoming` to a response, and routing is a `match` on the method and
the path's segments:

```ocaml
uses {Clock, Net.Listen(:8080), Shared}

type State(users: Map String)

let route (state: Shared State) (req: HTTP.Incoming) =
  match (req.method, HTTP.segments req) with
  | (HTTP.GET, ["users", id]) -> (
    match Map.get id (Shared.get state).users with
    | Some name -> HTTP.reply 200 name
    | None -> HTTP.reply 404 ""
  )
  | _ -> HTTP.reply 404 ""

with Shared.make State(users = {}) as state ->
  HTTP.serve! HTTP.Server(port = :8080) (route state)
```

`HTTP.Incoming` is the request as a server receives it, and a type of its
own rather than an `HTTPRequest`: it has a `path`, a `query`, `headers`, a
`body` and the `peer` it came from, and no URL, so it cannot be sent back
out by mistake. `segments` is the path split on `/` and decoded.

An `HTTP.Server` says how to serve. Only `port` is required, and the rest
have defaults: `limit = 256`, `max_body = 1MB`, `max_head = 16KB`,
`head_timeout = 10s`, `deadline = 30s`, `grace = 10s`.

```ocaml
HTTP.serve! HTTP.Server(port = :8080, limit = 64, max_body = 10MB, deadline = 5s) route
```

At most `limit` requests are handled at once; past that, new clients wait
in the system's queue. Each request is answered on its own:

| When | The answer |
|---|---|
| the handler raises | 500, for that request only |
| the handler takes longer than `deadline` | 503, and the handler is stopped |
| the head does not arrive within `head_timeout` | 408 |
| the body is larger than `max_body` | 413 |
| the head is larger than `max_head` | 431 |
| the method is not one `HTTP.Method` names | 501 |
| a header of the response breaks the header rule | 500 |

**On SIGTERM or Ctrl-C a server drains.** It stops accepting, gives the
requests in progress `grace` to finish, then stops the rest and the commands
they are waiting on, and returns. The process then exits as a stopped one
does, 143 or 130. A second signal stops it at once.

A handler is tested by calling it with a request made by `HTTP.incoming`,
with no socket:

```ocaml
test "an unknown user is 404" (fn t ->
  with Shared.make State(users = {}) as state ->
    t.eq 404 (route state (HTTP.incoming HTTP.GET "/users/9")).status)
```

Each connection answers one request and closes. `serve!` raises when it
cannot listen: the port is in use, or needs privilege.

### `Env`

```ocaml
get   : String -> Option String ! {Env}
get!  : String -> String ! {Env, Raise}
set   : String -> String -> Unit ! {Env}
clear : String -> Unit ! {Env}
all   : Unit -> List (String, String) ! {Env}
home  : Unit -> Path ! {Env}
user  : Unit -> String ! {Env}
read  : Path -> Result String (Map String) ! {Env, FS.Read}
read! : Path -> Map String ! {Env, FS.Read, Raise}
load  : Path -> Result String Unit ! {Env, FS.Read}
load! : Path -> Unit ! {Env, FS.Read, Raise}
```

The arguments of the script are not here. They are handed to the process
rather than read from the environment, so they are [`Proc.args`](#proc).

### `CSV`

```ocaml
parse          : String -> Result String (List (List String))
parse!         : String -> List (List String) ! {Raise}
parse_with     : String -> String -> Result String (List (List String))
parse_with!    : String -> String -> List (List String) ! {Raise}
stringify      : List (List 'a) -> String
stringify_with : String -> List (List 'a) -> String
read_file      : Path -> Result String (List (List String)) ! {FS.Read}
read_file!     : Path -> List (List String) ! {FS.Read, Raise}
rows           : Decoder 'a -> String -> Result String (List 'a)
```

Parses [RFC 4180](https://tools.ietf.org/html/rfc4180) CSV. A field can
carry quotes, written `""`. Double a quote inside one: `"say ""hi"""`.
`read_file` returns `Result String (List (List String))`. `read_file!`
raises.

```ocaml
import CSV

let rows = CSV.parse "name,age\nAlice,30"
-- [["name", "age"], ["Alice", "30"]]

let tsv = CSV.parse_with "\t" "a\tb\tc"

CSV.stringify [["x", "y,z"]]
-- x,"y,z"

match CSV.read_file ./data.csv with
| Ok rows  -> rows
| Error msg -> []
```

### `JSON`

```ocaml
parse            : String -> Result String JSON
parse!           : String -> JSON ! {Raise}
stringify        : JSON -> String
stringify_pretty : JSON -> String
read_file        : Path -> Result String JSON ! {FS.Read}
read_file!       : Path -> JSON ! {FS.Read, Raise}
null             : JSON
of_bool          : Bool -> JSON
of               : 'a -> Result String JSON
of!              : 'a -> JSON ! {Raise}
of_int           : Int -> JSON
of_float         : Float -> JSON
of_string        : String -> JSON
of_list          : List JSON -> JSON
of_map           : Map JSON -> JSON
null?            : JSON -> Bool
get_bool         : JSON -> Result String Bool
get_int          : JSON -> Result String Int
get_float        : JSON -> Result String Float
get_string       : JSON -> Result String String
get_array        : JSON -> Result String (List JSON)
get_object       : JSON -> Result String (Map JSON)
field            : String -> JSON -> Result String JSON
field!           : String -> JSON -> JSON ! {Raise}
decode           : Decoder 'a -> JSON -> Result String 'a
```

`JSON` is an opaque type. `parse` and `read_file` return
`Result String JSON`. The `!` forms raise. Each typed extractor returns a
`Result`.

`of` writes any value as JSON in one call, so a structure does not have to
be converted a piece at a time: numbers, text, every domain type, lists,
maps, options and records, and any nesting of them. A function, a resource
or a stream cannot be written, and that is the `Error`; `of!` raises
instead. The `of_*` builders take one converted value each.

JSON has no way to write an infinite number and none for NaN, so no `JSON`
value holds one. A `Float` has all three -- `1.0 / 0.0` is `inf` -- and each
door refuses it: `parse` and `read_file` answer `Error` for a number too
large to hold (`1e999999` reads as infinity), `of` answers `Error`, and
`of_float` and the `!` forms raise. The check is at the door so that reading
a value, writing it and showing it cannot fail.

A `Map` holds one type, so a document whose fields differ is a record.

`of_map` is the inverse of `get_object`. It writes the keys in the order that
the `Map` holds them, which keeps a diff small. A `Map` cannot hold a key
twice, so wand writes it once, at its first position. That is the value that
`Map.get` finds. Parsers disagree about a document that names a key twice.

```ocaml
import JSON

let j = JSON.parse! "{\"name\":\"Alice\",\"age\":30}"

match JSON.field "name" j with
| Ok v  -> JSON.get_string v    -- Ok "Alice"
| Error _ -> Error "missing"

-- Building JSON
JSON.stringify (JSON.of! [1, 2])              -- "[1,2]"
JSON.stringify (JSON.of! {name = "web"})      -- {"name":"web"}

-- A record is how a document with fields of different types is written.
type Pod(name : String, port : Int)
JSON.stringify (JSON.of! Pod(name = "web", port = 8080))
                                              -- {"name":"web","port":8080}

-- The precise builders are still there.
let arr = JSON.of_list [JSON.of_int 1, JSON.of_int 2]

match JSON.read_file ./config.json with
| Ok cfg -> JSON.field! "host" cfg
| Error msg -> JSON.of_string "localhost"
```

### `TOML`

```ocaml
parse      : String -> Result String TOML
parse!     : String -> TOML ! {Raise}
of         : 'a -> Result String TOML
of!        : 'a -> TOML ! {Raise}
stringify  : TOML -> String
read_file  : Path -> Result String TOML ! {FS.Read}
read_file! : Path -> TOML ! {FS.Read, Raise}
table?     : TOML -> Bool
array?     : TOML -> Bool
get_bool   : TOML -> Result String Bool
get_int    : TOML -> Result String Int
get_float  : TOML -> Result String Float
get_string : TOML -> Result String String
get_array  : TOML -> Result String (List TOML)
get_table  : TOML -> Result String (Map TOML)
field      : String -> TOML -> Result String TOML
field!     : String -> TOML -> TOML ! {Raise}
decode     : Decoder 'a -> TOML -> Result String 'a
```

`of` writes a value as TOML, which is what builds a document rather than
re-printing a parsed one. A TOML document is a table, so the value is a map
or a record; a bare number says so rather than producing something no parser
would read back. An array holds one type, as a wand list does, and a field
that is `None` is left out — TOML has no null, so writing one would not read
back the same.

`TOML` is an opaque type for any TOML value: a table, a string, an int, a
float, a bool or an array. The top-level parse always gives a table. Each typed
extractor returns a `Result`. `field` and `field!` walk the keys.

A table keeps its keys in the order the document wrote them, as a JSON
object and a YAML mapping do: `get_table` gives a `Map` in that order,
`decode` reads one in that order, and `stringify` writes them back in it.
A table built with `of` has the order of the map or the record it came
from. `stringify` writes a table's own values before its sub-tables,
because a value below a section header belongs to that section.

A dotted key is a key of the table its prefix names, as TOML 1.0 says:
`site.host = "x"` is the key `host` in the table `site`, at the top, in a
section, and inside an inline table.

```ocaml
import TOML

let cfg = TOML.parse! "[server]\nhost = \"localhost\"\nport = 8080\n"

let server = TOML.field! "server" cfg

match TOML.get_string (TOML.field! "host" server) with
| Ok h  -> h          -- "localhost"
| Error _ -> "?"

match TOML.get_int (TOML.field! "port" server) with
| Ok p  -> p          -- 8080
| Error _ -> 0

match TOML.read_file ./config.toml with
| Ok t    -> TOML.field! "database" t
| Error m -> TOML.parse! ""
```

### `YAML`

```ocaml
parse          : String -> Result String YAML
parse!         : String -> YAML ! {Raise}
parse_all      : String -> Result String (List YAML)
parse_all!     : String -> List YAML ! {Raise}
read_file      : Path -> Result String YAML ! {FS.Read}
read_file!     : Path -> YAML ! {FS.Read, Raise}
read_file_all  : Path -> Result String (List YAML) ! {FS.Read}
read_file_all! : Path -> List YAML ! {FS.Read, Raise}
mapping?       : YAML -> Bool
sequence?      : YAML -> Bool
null?          : YAML -> Bool
get_bool       : YAML -> Result String Bool
get_int        : YAML -> Result String Int
get_float      : YAML -> Result String Float
get_string     : YAML -> Result String String
get_sequence   : YAML -> Result String (List YAML)
get_mapping    : YAML -> Result String (Map YAML)
field          : String -> YAML -> Result String YAML
field!         : String -> YAML -> YAML ! {Raise}
decode         : Decoder 'a -> YAML -> Result String 'a
of             : 'a -> Result String YAML
of!            : 'a -> YAML ! {Raise}
of_json        : JSON -> YAML
stringify      : YAML -> String
stringify_all  : List YAML -> String
```

**Writing makes a new document.** `YAML.of` turns a value into YAML as
`JSON.of` does: a record's fields by their keys, a constructor by its
spelling, and a field that holds `None` left out. `stringify` writes one
document, and `stringify_all` writes several with `---` between them, the
form of a manifest file. `YAML.of_json` takes a JSON value, such as what an
encoder gives, and cannot fail:

```ocaml
FS.write_file! ./deploy.yaml (YAML.stringify_all [YAML.of_json (Service.encoder s), YAML.of_json (Deployment.encoder d)])
```

Writing does not edit a file in place. A document that is read and written
again loses its comments and its layout.

**One spelling for each value.** YAML can write a value in many ways, and
`stringify` always writes the same one: block style, two spaces for each
level, and a sequence indented under its key. A string has no quotes only
when no YAML reader can read it as something else; other strings are in
double quotes. That includes the YAML 1.1 words `yes`, `no`, `on`, `off`,
`y` and `n`, because kubectl and other 1.1 readers read those as booleans.
A whole `Float` keeps its `.0`, so `1.0` reads back as a `Float`.

**Scalars follow the YAML 1.2 core schema.** That is what these three rows
turn on, and each one is a real file read wrongly under 1.1:

| written | 1.1 | here |
|---|---|---|
| `on: push` | the key is the boolean `true` | the key is `"on"` |
| `- 2200:22` | base sixty, `132022` | the string `"2200:22"` |
| `restart: no` | the boolean `false` | the string `"no"` |
| `country: NO` | the boolean `false` | the string `"NO"` |

Only `true` and `false` are booleans. `yes`, `no`, `on` and `off` are words.
Quoting always makes a string, whatever the text looks like.

**`.inf` and `.nan` are refused.** A document is read into the same value
`JSON` uses, which has no way to hold either, so `parse` answers `Error`
rather than handing back a value that cannot be shown. A number too large to
hold reads as infinity and is refused the same way.

**`1.10` is a float**, under both schemas, so a chart version read unquoted
arrives as `1.1` and has lost a digit. Read it from a quoted string — a
chart writing `version: "1.10.0"` reads back whole, and one writing
`version: 1.10.0` is not a number at all, so it stays a string either way.
The one that bites is `version: 1.10`, which is a float and loses the zero.

**A file holds one document or many.** `parse` reads a file that holds one
and *fails* on a file that holds more, naming how many it found — taking the
first silently is how a script checks one third of a manifest and reports
that everything passed. `parse_all` reads them all, which is what a
Kubernetes manifest wants:

```ocaml
import YAML

let deployments =
  YAML.read_file_all! ./deploy.yaml
  |> List.filter (fn d ->
    YAML.field "kind" d |> Result.and_then YAML.get_string == Ok "Deployment")
```

Anchors are per document: `---` starts a new naming scope, so an alias
cannot reach into the document above it.

**Anchors, aliases and merge keys work**, because an `x-common` block merged
into several services is how a compose file avoids repetition. An explicit
key beats a merged one wherever it is written, and `<<: [*a, *b]` takes the
earlier one. Expansion is capped at 100,000 nodes: a dozen lines can
otherwise unfold into gigabytes, and a script reading a file it did not
write should not be where that is discovered.

**An unknown tag is refused, by name.** `!Ref` in a CloudFormation template
would otherwise parse, decode, and mean something entirely different from
what the file says. Refusing to read a file beats reading it wrongly. The
standard `!!str`, `!!int`, `!!float`, `!!bool` and `!!null` are honoured.

A key is a `String`, because `Map` is keyed by `String` and nothing in these
formats has another kind of key.

**Helm charts are not YAML.** A chart's templates are Go templates that
happen to produce it, so read the output of `helm template` rather than the
chart. The same holds for anything else templated before it is applied.

`decode` takes the same `Decoder 'a` as `JSON.decode` and `TOML.decode`,
including the ones derived from a type definition — so reading a manifest
into a record is the same job it is for the other two:

```ocaml
type Container(image: String, name: String)
type Spec(replicas: Int, containers: List Container)
```

### `Bool`

```ocaml
of_string  : String -> Result String Bool
of_string! : String -> Bool ! {Raise}
to_string  : Bool -> String
```

`&&`, `||` and `!` are the operations on a `Bool`, so this module holds the
two conversions an operator does not spell. `of_string` reads `"true"` or
`"false"`, in any case, and `to_string` writes one of them.

### `Float`

```ocaml
of_int   : Int -> Float
round    : Float -> Int
floor    : Float -> Int
ceil     : Float -> Int
abs      : Float -> Float
format   : Int -> Float -> String
of_string  : String -> Result String Float
of_string! : String -> Float ! {Raise}
to_string  : Float -> String
max      : Float -> Float -> Float
min      : Float -> Float -> Float
clamp    : Float -> Float -> Float -> Float
between? : Float -> Float -> Float -> Bool
```

`Float.format` writes a fixed number of digits after the point, and fills
them in: `Float.format 1 0.3333` is `"0.3"` and `Float.format 2 1.5` is
`"1.50"`. A width is a printing decision, so it answers a `String`.

`Float.to_string` is the text that `"%{f}"` gives: six significant digits
when they are enough for `Float.of_string` to read the same `Float` back,
and more digits only when they are not. So `Float.to_string 1.5` is
`"1.5"`, and `Float.to_string (0.1 + 0.2)` is `"0.30000000000000004"`.

These functions cross between the two members of `Num`. Arithmetic never
converts for you. `1.5 + 1` is a type error, and it names these functions. So
you always write the crossing:

```ocaml
import Float

Float.of_int 3          -- 3 : Float
Float.round 2.5         -- 3, halves rounding away from zero
Float.round (- 2.5)     -- -3
Float.floor (- 2.1)     -- -3
Float.ceil 2.1          -- 3
Float.abs (- 2.5)       -- 2.5
```

`Float.of_string` parses text. `JSON`, `TOML` and `Decode` read a float out
of a document.

### `Int`

```ocaml
abs       : Int -> Int
pow       : Int -> Int -> Int ! 'e
max_value : Int
min_value : Int
of_string  : String -> Result String Int
of_string! : String -> Int ! {Raise}
to_string  : Int -> String
max       : Int -> Int -> Int
min       : Int -> Int -> Int
clamp     : Int -> Int -> Int -> Int
between?  : Int -> Int -> Int -> Bool
```

What an operator does not spell. Arithmetic is `+ - * / %`, so this module
is the remainder: distance from zero, repeated multiplication, the ends of
the range, and reading one from text and writing one as text.

```ocaml
Int.abs (-7)            -- 7
Int.pow 2 10            -- 1024
Int.max_value           -- 4611686018427387903
```

`abs` is `Int`-only rather than `Num`-polymorphic, because `Float.abs`
already answers on the other side and arithmetic never crosses between the
two for you.

`pow` with a negative exponent divides, and `Int` division truncates toward
zero, so `Int.pow 2 (-1)` is `0`. A base of zero with a negative exponent
divides by zero, exactly as writing that division would.

`max_value` and `min_value` name the range that
[`Int`](#primitives) already documents. Arithmetic outside it is a runtime
error rather than a wrap, and it is not the `Raise` effect.

`Int.of_string` reads an `Int` from text, and `Int.to_string` writes one as
text. There is no `Int.to_float`: a crossing between the two members of
`Num` is in `Float`, so it is `Float.of_int`. Drawing a number is
`Random.int`, which carries the effect that belongs with it.

### `Duration`

```ocaml
zero     : Duration
seconds  : Int -> Duration
minutes  : Int -> Duration
hours    : Int -> Duration
days     : Int -> Duration
weeks    : Int -> Duration
scale    : Int -> Duration -> Duration
format   : Duration -> String
to_ms    : Duration -> Int
of_string  : String -> Result String Duration
of_string! : String -> Duration ! {Raise}
to_string  : Duration -> String
max      : Duration -> Duration -> Duration
min      : Duration -> Duration -> Duration
clamp    : Duration -> Duration -> Duration -> Duration
between? : Duration -> Duration -> Duration -> Bool
```

### `Size`

```ocaml
to_bytes : Size -> Int
of_bytes : Int -> Size
format   : Size -> String
of_string  : String -> Result String Size
of_string! : String -> Size ! {Raise}
to_string  : Size -> String
max      : Size -> Size -> Size
min      : Size -> Size -> Size
clamp    : Size -> Size -> Size -> Size
between? : Size -> Size -> Size -> Bool
```

A size literal carries the units it was written in, and `to_bytes` reads
it as a number: `100MB` is `100000000`, because `KB` is the SI thousand
and not 1024. Going the other way has to pick units, so `of_bytes` picks
bytes and stays exact — `Size.of_bytes 6466` is `6466B`. `format` is the
readable spelling of the same size, `"6.5KB"`, the way `Duration.format`
renders a duration. `to_string` keeps the units, as `"%{s}"` does:
`Size.to_string 6466B` is `"6466B"`, and `Duration.to_string 90s` is
`"90s"`. A byte count below zero reads as `0B`.

[`FS.size`](#fs) answers a `Size`, in bytes, so a threshold is the literal
it is: `FS.size! p < 4KB`.

### `Port`

```ocaml
to_int   : Port -> Int
of_int   : Int -> Result String Port
of_string  : String -> Result String Port
of_string! : String -> Port ! {Raise}
to_string  : Port -> String
max      : Port -> Port -> Port
min      : Port -> Port -> Port
clamp    : Port -> Port -> Port -> Port
between? : Port -> Port -> Port -> Bool
```

The colon is the literal's punctuation and stays in every string a port
makes, so `"host%{:8080}"` is `"host:8080"` — the address, and
`Port.to_string :8080` is `":8080"`. Use `to_int`
where a command wants the number as an argument of its own, as in
`$(nc -z localhost %{Port.to_int port})`.

`of_int` refuses a number that is not a port. A port is 0 to 65535, and
70000 is a mistake rather than a maximum, so it answers an `Error` where
[`Size.of_bytes`](#size) clamps.

### `IPv4`

```ocaml
octets    : IPv4 -> (Int, Int, Int, Int)
to_int    : IPv4 -> Int
of_int    : Int -> Result String IPv4
private?  : IPv4 -> Bool
loopback? : IPv4 -> Bool
to_string : IPv4 -> String
of_string : String -> Result String IPv4
of_string! : String -> IPv4 ! {Raise}
max       : IPv4 -> IPv4 -> IPv4
min       : IPv4 -> IPv4 -> IPv4
clamp     : IPv4 -> IPv4 -> IPv4 -> IPv4
between?  : IPv4 -> IPv4 -> IPv4 -> Bool
```

The literal checks itself — each octet is 0 to 255, and no octet has a
leading zero, or it is a lex error naming the rule — and the language orders
addresses numerically, so
`10.0.0.2 > 10.0.0.1` and `List.sort` agrees where sorting the text would
not. There is no `compare` here for that reason.

`to_int` is the address as the number it is, and every question about a
network is arithmetic on it. Doing that octet by octet is how an off-by-one
gets in one octet at a time.

**`010.8.8.8` is not an address.** A leading zero is octal to libc, and to
every resolver reading the same text, so `010.8.8.8` there is 8.8.8.8. Read
as decimal it is 10.8.8.8, which is private. A script that asks `private?`
and then hands the text to a command would check one host and reach another,
so wand refuses the spelling and there is one reading. `IPv4.of_string` and
`CIDR.of_string` answer the same way, as does a literal.

`private?` is the three RFC 1918 ranges — `10.0.0.0/8`, `172.16.0.0/12`,
`192.168.0.0/16` — and nothing else. A caller asking about link-local or
multicast is asking a different question, and [`CIDR.contains?`](#cidr)
answers it against the range they name.

### `CIDR`

```ocaml
contains? : CIDR -> IPv4 -> Bool
network   : CIDR -> IPv4
prefix    : CIDR -> Int
first     : CIDR -> IPv4
last      : CIDR -> IPv4
count     : CIDR -> Int
to_string : CIDR -> String
of_string : String -> Result String CIDR
of_string! : String -> CIDR ! {Raise}
of_parts  : IPv4 -> Int -> Result String CIDR
max       : CIDR -> CIDR -> CIDR
min       : CIDR -> CIDR -> CIDR
clamp     : CIDR -> CIDR -> CIDR -> CIDR
between?  : CIDR -> CIDR -> CIDR -> Bool
```

`contains?` is what the type was missing. A network may be written from an
address inside it — `10.0.0.5/8` is how an `ip addr` line spells one — so
the prefix is what decides the range and every function here reads through
it. `CIDR.network 10.0.0.5/8` is `10.0.0.0`.

`first` and `last` are the addresses the prefix bounds: host bits all clear,
and all set. They are not "the first usable host" and "the broadcast
address", which are conventions of particular network sizes — a `/31` on a
point-to-point link has neither.

Networks order by where they start and then by how far they reach, so
`9.0.0.0/8 < 10.0.0.0/8 < 10.0.0.0/16`. As text the first two sort the other
way round.

### `Glob`

```ocaml
matches?  : Glob -> Path -> Bool
base      : Glob -> Path
to_string : Glob -> String
of_string : String -> Result String Glob
of_string! : String -> Glob ! {Raise}
```

[`FS.glob`](#fs) answers which files a pattern selects, and needs `FS.Read`
to say so. `matches?` answers a narrower question — whether a *name* is one
the pattern would select — and needs no effect, because the pattern and the
path are both already in hand. It is a builtin rather than the rules written
again in wand: it compiles the pattern the way `FS.glob` does, so the two
read a pattern the same way.

They do not answer the same question, and on one case they differ. A glob
matches a name, so `matches? *.txt ./notes.txt` is true whether `notes.txt`
is a file or a directory — `matches?` reads no effect and cannot look. But
`FS.glob` answers with files, so a directory called `notes.txt` is not in
its answer. [`FS.dir?`](#fs) is what tells the two apart, and
[`FS.list_dir`](#fs) is what reads a directory's entries.

A leading `./` is not part of either side. It is a way of writing "here", so
it comes off the pattern and the path before they meet.

`of_string` is the only way to build a glob from text, and the only way to
write one that begins with a bare name — `src/**/*.ts` as a literal reads as
a variable called `src`, so a literal has to be written `./src/**/*.ts`.
Text with no `*`, `?` or `[` is refused: it names one file, which is what a
[`Path`](#path) is for, in a type whose functions are about naming a file
rather than selecting several. An unclosed character class is refused here
too, rather than raising the first time the pattern is matched.

`base` is the directory part before the first wildcard — where a walk over
the pattern has to start, and above which is ground it cannot reach.
`Glob.base ./src/**/*.ts` is `./src`. A pattern whose first segment is
already a wildcard answers `.`, since there is no directory above it to
begin from.

### `Version`

```ocaml
major           : Version -> Int
minor           : Version -> Int
patch           : Version -> Int
core            : Version -> Version
prerelease      : Version -> Option String
build           : Version -> Option String
stable?         : Version -> Bool
to_string       : Version -> String
of_string       : String -> Result String Version
of_string!      : String -> Version ! {Raise}
of_parts        : Int -> Int -> Int -> Result String Version
bump_major      : Version -> Version
bump_minor      : Version -> Version
bump_patch      : Version -> Version
with_prerelease : Option String -> Version -> Result String Version
with_build      : Option String -> Version -> Result String Version
max             : Version -> Version -> Version
min             : Version -> Version -> Version
clamp           : Version -> Version -> Version -> Version
between?        : Version -> Version -> Version -> Bool
```

The type is [Semantic Versioning 2.0.0][semver], and the spec's grammar is
what a literal and `of_string` are both checked against. So a value of this
type is a semantic version: `01.2.3` and `1.2.3-01` are refused, because a
numeric identifier with a leading zero is not one, and `1.2.3-alpha_1` is
refused because `_` is not in the identifier set.

There is no `compare`. Ordering is the language's — `<`, `>` and `List.sort`
read a version by the spec's precedence rules, so
`1.0.0-alpha < 1.0.0-alpha.1 < 1.0.0-alpha.beta < 1.0.0-beta < 1.0.0` is
written the way it reads. Build metadata takes no part in precedence, as
rule 10 requires, so two versions differing only in their build compare
equal.

`of_string` reads two spellings a literal cannot. Build metadata, because
`+` is the addition operator and a literal reading `1.2.3+1` could not tell
it from arithmetic. And a leading `v`, because a git tag and a release note
write one: the `v` is dropped rather than kept, since the spec's FAQ calls
it a prefix and not part of the version, and keeping it would make `v1.2.3`
and `1.2.3` two values that order the same and print differently.

Each `bump_` clears everything below it, prerelease and build included: a
prerelease named a run-up to the version being stepped away from, and none
of it survives the step. `bump_patch` has one exception, which is rule 9
read forwards — a prerelease precedes the release it names, so
`bump_patch 1.2.3-rc.1` is `1.2.3` rather than `1.2.4`. Going to `1.2.4`
would step over the release the prerelease was for.

`with_prerelease` answers a `Result` because a prerelease is grammar rather
than text to escape: nothing turns `rc 1` into an identifier, so text that
is not one is reported instead of being quietly rewritten.

[semver]: https://semver.org/spec/v2.0.0.html

### `URL`

```ocaml
scheme          : URL -> String
hostname        : URL -> String
host            : URL -> String
port            : URL -> Option Port
username        : URL -> Option String
password        : URL -> Option String
origin          : URL -> String
path            : URL -> Path
query           : URL -> Map String
query_list      : URL -> List (String, String)
fragment        : URL -> Option String
to_string       : URL -> String
of_string       : String -> Result String URL
of_string!      : String -> URL ! {Raise}
with_scheme     : String -> URL -> Result String URL
with_hostname   : String -> URL -> Result String URL
with_port       : Option Port -> URL -> URL
with_username   : Option String -> URL -> URL
with_password   : Option String -> URL -> URL
with_path       : Path -> URL -> URL
with_query      : Map String -> URL -> URL
with_query_list : List (String, String) -> URL -> URL
with_fragment   : Option String -> URL -> URL
join            : String -> URL -> Result String URL
join!           : String -> URL -> URL ! {Raise}
encode          : String -> String
decode          : String -> Result String String
decode!         : String -> String ! {Raise}
```

Every accessor is total. The value is a URL already — a literal, or
`URL.of_string` having checked one — so a part it does not hold answers `""`
or `None` rather than an error. `https://example.com` states no port, no
query and no fragment, and none of that is a failure.

`hostname` is the domain alone and `host` is the domain with the port, which
is the split the web platform uses. Naming the bare one `host` would read
correctly to anyone who had not met the other spelling and silently wrongly
to everyone who had.

`port` answers an `Option` rather than filling in a default. The default
follows from the scheme, 443 for https and 80 for http, and a caller passing
the port on to something else needs to know whether the URL named one.

`username` and `password` are two `Option`s rather than one pair, because a
URL may carry either: `https://:pw@host` has a password and no username. An
empty half is `None`, so "has one" is not two questions. Both are
percent-decoded, as every accessor here is.

`origin` is scheme, host and port — what two URLs have to share to address
the same server, and the reason it is one function rather than three read
together. The userinfo is not part of it: credentials do not change what is
addressed. It is written as the URL wrote it, so it says whether two URLs
*state* the same origin; see the note on normalization below.

`path` answers a [`Path`](#path), so it composes with the module that
already knows about segments and extensions. A URL with no path addresses
`/`.

`query` percent-decodes the keys and values, and reads `+` as a space: a
query string is form-encoded in practice, and a caller asking for `q` wants
what was typed. A repeated key keeps its last value, because that is what a
`Map` holds; `query_list` answers every pair in the order the URL wrote them.
`decode` is the one that leaves `+` alone.

`of_string` is `URL.of_string` named from this side, and it is the only way
to build some URLs. A `,` and a `;` are legal in a URL and both end a URL
*literal*, because they are the punctuation of the expression around it — as
do the brackets of an IPv6 host:

```ocaml
URL.of_string "https://example.com/s?tags=a,b"    -- Ok(...)
URL.of_string "http://[::1]:8080/health"          -- Ok(...)
```

`join` resolves a reference the way a browser resolves the href of a link,
following RFC 3986: an absolute reference replaces the base, `/x` keeps the
host, `?q` and `#f` keep everything to their left, and a relative path is
merged against the base's directory and then has its `.` and `..` removed. A
`..` that would climb past the root is dropped rather than escaping the
authority. It answers a `Result` because an absolute reference is itself a
URL, and the text handed in may not be one.

`encode` covers everything outside the unreserved set, `/` and `&` included,
so its result is safe as one path segment or one query value. `with_query`
encodes for you, which is what stops an `&` in a value from becoming a
separator, and `with_query_list` is the one that can write the repeated key
`query_list` can read — a `Map` holds one value per key.

The `with_` functions each replace one part. Two answer a `Result`, because
their argument has to be a URL part in its own right: a scheme that is not
http, or a host holding a space, does not become one by being escaped, and
escaping it quietly would answer a URL addressing something else. The rest
encode what they are given and cannot fail. `with_path` keeps a path's `/`
separators and only escapes what cannot appear in a URL at all, and gives a
path a leading `/` if it has none, because a URL path is absolute.
`with_username` and `with_password` escape strictly: `@` and `:` delimit the
authority, so a password holding one would otherwise move the host.

This module does not normalize. It keeps the scheme, host and escapes as
they were written, where a browser's parser would lowercase the first two and
drop a default port. That matches how `DateTime` keeps the offset it was
written with. It also means `URL.host a == URL.host b` is a test of what two
URLs say, not of where they point.

### `Par`

```ocaml
map     : Int -> ('a -> 'b ! 'e) -> List 'a -> List (Result String 'b) ! 'e
each    : Int -> ('a -> 'b ! 'e) -> List 'a -> Unit ! 'e
each_stream : Int -> ('a -> 'b ! 'e) -> Stream {..} 'a -> Unit ! 'e
race    : List (Unit -> 'a ! 'e) -> Result String 'a ! 'e
all!    : List (Unit -> 'a ! 'e) -> 'a ! {Raise | 'e}
timeout : Duration -> (Unit -> 'a ! {Clock | 'e}) -> Result String 'a ! {Clock | 'e}
```

Fork-join parallelism, and nothing else:

```ocaml
Par.map  : Int -> ('a -> 'b ! 'e) -> List 'a -> List (Result String 'b) ! 'e
Par.each : Int -> ('a -> 'b ! 'e) -> List 'a -> Unit ! 'e
```

`each` drops what its function returns, as `List.each` does. The first
argument is the largest number of workers to run at one time. You state it,
because how much a script may do at once is a decision about the machine. The
results come back in the order of the list, not in the order they finished. An
element whose work raises comes back as an `Error` in its place. It does not
fail the others.

```ocaml
Par.map 4 (fn x -> x * 2) [1, 2, 3]        -- [Ok 2, Ok 4, Ok 6]
Par.map 4 (fn m -> Map.get! "k" m) [{k = 1}, Map.empty]
                                           -- [Ok 1, Error "map key not found: k"]
```

`each_stream` is `each` for a stream. It runs `f` on each element side by
side, at most `limit` at a time, on the calling domain. At the limit it
stops reading until one ends, so a source that waits, such as a port
accepting connections, waits too. An element whose `f` raises stops the
others and the read, and the failure is raised; to go on past one, catch
it in `f`. An element that is a connection is closed when its `f` ends.

```ocaml
Net.listen :9000 |> Par.each_stream 64 echo!
```

A worker never outlives the call. There is no handle to a running worker.
The functions of this module are the only way to start one. So there is nothing to
await, and no function changes because a worker calls it.

`race` runs every thunk at once and answers with the first to finish:

```ocaml
match Par.race [fn () -> $(curl %{a}), fn () -> $(curl %{b})] with
| Ok body   -> body
| Error why -> "both mirrors failed: %{why}"
```

First to *finish*, not first to succeed. A loser that raises is discarded.
A winner that raises comes back as `Error`, the way `map` puts a raise in
the element's place rather than failing the call. An empty list is an
`Error`.

`race` takes no worker limit, where `map` and `each` do. The count is the
length of the list, and the list is at the call site, so there is nothing
left to state.

**A race bounds when you get the answer, not when the machine goes quiet.**
The losers are told to stop, and each one stops at its next step, gives
back what it holds, and is joined before `race` returns. A loser doing wand
work stops at once. A loser waiting on a command waits for that command:
wand asks a worker to stop, and a worker inside a subprocess cannot answer
until the subprocess does. Put `Shell.timeout` in the thunk to bound that:

```ocaml
Par.race (List.map (fn u -> fn () -> Shell.timeout 2s (fn () -> $(curl %{u}))) mirrors)
```

**A race inside a handler runs every branch.** Each branch performs its
effects where the race was written, so a mock around the race answers all of
them, and `--dry-run` and `--trace` report all of them:

```ocaml
Test.with_shell mocks (fn () -> Par.race [fn () -> probe a, fn () -> probe b])
```

`all!` runs every branch at once, until the first one ends. It is for work
that runs side by side for as long as a service does: a server and the jobs
beside it.

```ocaml
Par.all! [
  fn () -> HTTP.serve :8080 256 (handle state),
  fn () -> Clock.every 1h (fn () -> refresh state)
]
```

When one branch ends, the others are told to stop and are joined, as the
losers of a race are. A branch that raised makes `all!` raise the same
failure, so a service that dies exits with an error instead of going quiet.
A branch that returned makes `all!` return its value. An empty list raises.
There is no plain `all`: a failure as a value is what `race` gives.

`timeout` puts a deadline on wand code, where `Shell.timeout` puts one on a
command:

```ocaml
match Par.timeout 30s (fn () -> poll_until_ready ()) with
| Ok v      -> v
| Error why -> "gave up: %{why}"
```

It is a race between the work and a sleeper, so it waits a length rather
than waiting until an instant — the difference that keeps it right on a
machine whose clock steps. The `Error` says how long it waited.

The work is asked to stop when the deadline passes, and stops at its next
step, giving back what it holds. Work inside a command finishes that
command first. Put `Shell.timeout` in the thunk to bound that too. A thunk
that raises comes back as `Error`, as it does under `race`.

**A deadline under a handler for `Clock.sleep` is refused.** Under
`Test.with_clock` the sleeper takes no time, so the deadline would pass
before any real work finished. Put that handler inside the thunk —
`Par.timeout d (fn () -> Test.with_clock (fn () -> work ()))`. Under any
other handler the deadline stands, and the wait is real.

**Pure work runs in parallel, and effects run where the call is.** An item
starts on a pool of domains, one for each core, so work that only computes
runs in parallel. At an item's first effect, the rest of that item moves to
the calling domain and runs there as a lightweight task. Tasks wait side
by side, and a command, a sleep or a stream suspends only its own task. So
twenty slow commands overlap, and a limit of 500 is not bounded by the
number of cores.

`Par` remembers, for each function it is given, how long the function ran
before its first effect or its end. A function that took less than 50
microseconds the last time runs on the calling domain from the start,
because handing it to the pool and back would cost more than the work. A
function that computes for longer goes to the pool. Where an item runs
changes how fast it finishes, never what it does.

**A handler always reaches a worker.** Every effect runs on the calling
domain, inside the handlers the call is inside. A mock, `--dry-run` and
`--trace` see every item's effects, and work that you move into `Par` never
escapes a test.

An item that computes a lot *after* its first effect runs on the calling
domain with the other tasks, on one core. To get the parallelism back, do
the computing in its own `Par` call, before or after the effects.

---

### `Shared`

```ocaml
make   : 'a -> Resource {..} (Shared 'a)
get    : Shared 'a -> 'a ! {Shared}
update : Shared 'a -> ('a -> 'a) -> 'a ! {Shared}
wait   : Shared 'a -> ('a -> Bool) -> 'a ! {Shared}
```

State that changes. A `Shared` holds one value, and the only way to change
it is to give `update` a function from the old value to the new one. It is
how a service keeps state between requests, usually one record with
everything in it:

```ocaml
type Counts(hits: Int, names: List String)

with Shared.make Counts(hits = 0, names = []) as counts ->
  Par.each 64 (fn name ->
    Shared.update counts (fn c -> Counts(c, hits = c.hits + 1, names = name :: c.names)))
    names
```

**Updates happen one at a time.** None is lost when many run at once, and a
change to several fields of a record is one step. The function given to
`update` performs nothing, and it runs without being interrupted by other
work. A second update of the same `Shared` that starts inside it raises.

**`update` answers the value from before the update**, as `getAndUpdate`
does in Java. What an update removes is gone once it is done, so this is
the only way to take it out and keep it:

```ocaml
let lines = Shared.update outbox (fn _ -> [])    -- what was there, now empty
let n = Shared.update counter (fn c -> c + 1)     -- the number this caller took
```

The new value is the function applied to the old one: `let now = f old`.
The function is pure, so that is the value the update stored. A `get` after
the update is not the same thing, since another update may come between.

**A `Shared` exists only inside its `with`.** When the `with` ends, a `get`
or an `update` raises. A function uses one only if it is passed one, so
there is no global state to find.

**A `Shared` cannot hold another `Shared`**, through a list, a map, a
record field or anything else. An update is one step, and an inner `Shared`
would make it two. The typechecker refuses it:

```ocaml
with Shared.make 0 as a -> with Shared.make [a] as b -> ...
-- type error: a Shared cannot hold another Shared, and this one holds
--             List (Shared Int)
```

Keep the inner state in the outer value, or make two side by side.

`get` returns a value like any other, so it does not change under you. Read
again to see an update made since. Reading and updating perform `Shared`:
two reads can disagree, so a file that keeps state says so in its manifest.
Both are operations, `Shared!get` and `Shared!update`, so a handler can
answer them:

```ocaml
handle Shared.get counts with
| Shared!get _ k -> k Counts(hits = 7, names = [])
```

All updates to one `Shared` wait for each other, even when they touch
different parts of it. Where that is too slow, use several `Shared` values.

**`wait` blocks until the value passes a test**, and answers it. A fiber
that waits for work wakes the moment another fiber's update gives it
some, with no polling:

```ocaml
let rec writer outbox conn =
  let _ = Shared.wait outbox (fn lines -> lines != []);
  List.each (fn l -> Net.write! conn l) (Shared.update outbox (fn _ -> []));
  writer outbox conn
```

It answers at once when the test holds now. Otherwise every update of the
`Shared` tests the value again, in each fiber that waits on it, wherever
that fiber is: inside another `Par` as well. The test is pure. The wait is
a cancellation point, so `Par.timeout` and a stopped `Par` end it. It is the
operation `Shared!wait`, so a handler can answer it.

Something else has to make the update, so a wait belongs inside `Par`,
beside the work that changes the value. Outside `Par`, a test that does not
hold raises: nothing could ever make it hold, and a wait that cannot end is
a hang.

### `Shell`

```ocaml
run!    : Command -> String ! {Raise, Shell}
run     : Command -> Result String String ! {Shell}
inspect! : Command -> String ! {Raise, Shell}
inspect  : Command -> Result String String ! {Shell}
inspect_with! : Command -> String -> String ! {Raise, Shell}
inspect_with  : Command -> String -> Result String String ! {Shell}
in_dir  : Path -> Command -> Command
query   : Command -> ShellResult ! {Shell}
stream  : Command -> Stream {Raise, Shell | ..} String
stream_err    : Command -> Stream {Raise, Shell | ..} String
spawn         : Command -> Resource {Raise, Shell | ..} Process
read_line     : Process -> Option String ! {Shell}
read          : Int -> Process -> String ! {Shell}
read_err_line : Process -> Option String ! {Shell}
read_err      : Int -> Process -> String ! {Shell}
write         : String -> Process -> Result String Unit ! {Shell}
write!        : String -> Process -> Unit ! {Raise, Shell}
close         : Process -> ShellResult ! {Shell}
ok?     : ShellResult -> Bool
failed? : ShellResult -> Bool
timeout : Duration -> (Unit -> 'a ! 'e) -> Result String 'a ! {Clock | 'e}
```

`run!` and `query` are what `$(cmd)` and `$?(cmd)` are, over a command built
somewhere else. See [A command as a value](#a-command-as-a-value-).

`inspect!` and `inspect` are `run!` and `run` for a command that only reads.
Use them only for a command that changes nothing, such as a query, a
listing or a status, because a rehearsal runs them for real. See
[What a rehearsal does](#what-a-rehearsal-does). `inspect_with!` and
`inspect_with` also write text to the command's stdin, in the way that
`input |> $(cmd)` writes it. For example, a server-side dry run:
`json |> Shell.inspect_with! $*(kubectl apply --dry-run=server -f -)`.

`in_dir` gives a command a directory to run in. See
[Running a command in another directory](#running-a-command-in-another-directory).

`stream` reads a command's output as it arrives. See
[Streaming a command](#streaming-a-command). `stream_err` reads its stderr
the same way, and leaves its stdout to wand's own.

`spawn` keeps a command running for the length of a `with`, to write to its
stdin and read its stdout and stderr as it goes: a REPL, a language server,
a worker that takes jobs on stdin.

```ocaml
uses {Shell(python3)}

with Shell.spawn $*(python3 -i -q) as py -> (
  Shell.write! "print(6 * 7)\n" py;
  Shell.read_line py                -- Some "42"
)
```

The process is read and written the way a `Net` connection is.
`read_line` answers the next stdout line, `None` once stdout has ended;
`read n` answers up to `n` bytes, for a protocol framed by length rather
than by line. `read_err_line` and `read_err` read stderr apart, so a
script can tell a result from a warning. `write` answers `Error` when the
child has stopped reading, and adds nothing: a line needs its `"\n"`.

`close` closes stdin, waits for the child to end, and answers a
`ShellResult` with its exit code and the stdout and stderr nothing read.
The `with` stops a child that was not closed: stdin closed, then SIGTERM,
then SIGKILL after five seconds. Reading or writing after either raises.

A read or a write waits in its own fiber. A timeout is `Par.timeout` around
a read, and a child written to and read from at once is two branches of
`Par.all!`. Under `--dry-run` the child is not started, and the script is
handed a process that reads nothing.

Reading what a command wrote. See [Decoders](#decoders).

`ok?` and `failed?` are the same question asked either way, because half the
time the failing branch is the one a script is written around. `!` negates a
Bool but not a predicate waiting for its argument, so `!(Shell.ok? r)` needs
the brackets and `List.filter Shell.failed?` needs nothing.

`timeout` puts a deadline on the commands a thunk runs:

```ocaml
match Shell.timeout 30s (fn () -> $(curl %{url})) with
| Ok body   -> body
| Error why -> "gave up: %{why}"
```

A command that has not finished in time is sent SIGTERM, and SIGKILL five
seconds later. The grace is fixed, and is not a second parameter: a caller
who wants to think about TERM against KILL should write the signal handling
out instead.

The `Error` names the command and the deadline, because that message ends
up in a log and "timed out" alone says nothing. Only a deadline produces
one. Every other failure passes through, so a command that exits non-zero
raises as it always does.

Three things to know:

- **The deadline is per command.** A thunk that runs three commands may
  take three deadlines. For a bound on everything a thunk does, including
  the wand code between the commands, see `Par.timeout`.
- **A virtual clock does not shorten it.** The wait belongs to the
  operating system, not to wand, so `Test.with_clock` cannot answer it.
  Test a timeout against a command that really waits.
- **A killed command may leave children.** wand signals the command it
  started. `sh -c "sleep 30"` leaves the `sleep` when the shell is killed;
  wand stops waiting on it rather than waiting for a process it did not
  start.

```ocaml
let ahead = Decode.run Decode.int $(git rev-list --count HEAD)
```

### `Hash`

```ocaml
type Algorithm = Sha256 | Sha512 | Sha1 | Md5
type Hash(algorithm: Algorithm, hex: String)

string    : Algorithm -> String -> Hash
file      : Algorithm -> Path -> Result String Hash  ! {FS.Read}
file!     : Algorithm -> Path -> Hash                ! {FS.Read, Raise}
hmac      : Algorithm -> String -> String -> Hash
equal?    : Hash -> Hash -> Bool
name      : Algorithm -> String
hex       : Hash -> String
base64    : Hash -> String
algorithm : Hash -> Algorithm
of_hex    : Algorithm -> String -> Result String Hash
of_hex!   : Algorithm -> String -> Hash ! {Raise}
```

Hashes without a subprocess. A checksum written by `Shell(shasum)` tells a
reviewer that a binary ran and nothing about what was verified, and it does
not run everywhere: the tool is `shasum` on macOS and `sha256sum` on most
Linux images. A hash is arithmetic, and it should not depend on which
machine the script woke up on.

```ocaml
uses {FS.Read}
import Hash

Hash.string Hash.Sha256 body |> Hash.hex
Hash.file!  Hash.Sha256 ./dist/wand.tar.gz |> Hash.hex
```

The type and its functions were two modules, `Digest` and `Hash`, until
0.113.0 (#215). `import Digest` and every `Digest.` name are now errors
that say so, and `wand t --fix` writes `Hash` in their place.

**Hashing performs nothing.** `string`, `hmac` and every `Base64` function
reach nothing outside the program and answer the same twice, so they fit
none of the three things that [earn a label](#what-earns-a-label) and carry
none. Only `file` reaches outside, and what it carries is `FS.Read` for the
*read* — through an `Hash!file` operation, so `--dry-run`, `--trace` and
a test's mock see it the way they see `FS!read_file`. It reads the file in
blocks and never holds it, which is what makes a checksum of a release
archive possible at all.

`hmac` takes the key first and the message second, because a key is bound
once and a message is what varies, so a partial application reads as the
thing being built:

```ocaml
let sign = Hash.hmac Hash.Sha256 secret
let a = sign body
```

**`equal?` is constant-time and `==` is not.** Both compare hashes. Use
`equal?` when the hash on one side came from somebody else — a webhook
signature, a token — because a comparison that stops at the first wrong byte
tells an attacker who can measure replies how much of the value they have
guessed. A deploy script checking a published checksum is not that case, and
`==` is right there. The lengths are compared before the bytes, and a
hash's length is public.

A hash is a type rather than a hex `String`, which buys two things.

**It carries which algorithm made it**, so comparing a sha256 against a
sha512 is a question the checker answers rather than a `false` that reads
like a failed verification. `of_hex` takes the algorithm because the text
cannot supply it: 64 hex digits are a sha256 or half a sha512, and which one
they are comes from whoever read them out of a file.

**One value has two renderings.** Checksum files are hex; S3 ETags and
subresource integrity are base64. Two accessors say that, where a `String`
return would need two families of function:

```ocaml
Hash.string Hash.Sha256 "abc" |> Hash.hex
-- "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
Hash.string Hash.Sha256 "abc" |> Hash.base64
-- "ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="
```

`hex` and `algorithm` answer the same as the fields `h.hex` and
`h.algorithm`. The functions are the spelling that pipes.

`Sha256` and `Sha512` are for new work. `Sha1` and `Md5` are here for
interop and nothing else: git names objects with sha1 and S3 ETags are md5,
so a script matching one is not making a mistake. Leaving them out would not
stop anyone using them — it would send them to `Shell(md5sum)`, where the
manifest names a binary again.

### `Base64`

```ocaml
encode      : String -> String
decode      : String -> Result String String
decode!     : String -> String ! {Raise}
encode_url  : String -> String
decode_url  : String -> Result String String
decode_url! : String -> String ! {Raise}
```

Two alphabets, because both are load-bearing. The standard one is
RFC 4648 §4 and is what a basic-auth header and a kubeconfig secret use. The
URL-safe one is §5, with `-` and `_` where the standard has `+` and `/`, and
is what a JWT and a query parameter use. They are not interchangeable, so
each gets a name rather than the choice going into a flag that reads as a
detail.

**`encode` pads. `decode` accepts padded and unpadded input.** Padding is
required by the standard and omitted by most JWT producers, so a decoder
that insisted on it would reject the input people actually have. Strict out
and lenient in is the only pairing that round-trips against the rest of the
world.

```ocaml
Base64.encode "f"        -- "Zg=="
Base64.decode "Zg"       -- Ok "f"
Base64.decode "Zg=="     -- Ok "f"
```

A `String` [holds bytes](#a-string-is-bytes), so decoding answers a `String`
without lying about what is in it. Printing one writes rubbish if it is not
text.

### `Decode`

```ocaml
int      : Decoder Int
float    : Decoder Float
string   : Decoder String
bool     : Decoder Bool
field    : String -> Decoder 'a -> Decoder 'a
optional : String -> Decoder 'a -> Decoder (Option 'a)
list     : Decoder 'a -> Decoder (List 'a)
dict     : Decoder 'a -> Decoder (Map 'a)
nullable : Decoder 'a -> Decoder (Option 'a)
map      : ('a -> 'b) -> Decoder 'a -> Decoder 'b
map2     : ('a -> 'b -> 'c) -> Decoder 'a -> Decoder 'b -> Decoder 'c
map3     : ('a -> 'b -> 'c -> 'd) -> Decoder 'a -> Decoder 'b -> Decoder 'c -> Decoder 'd
and_map  : Decoder 'a -> Decoder ('a -> 'b) -> Decoder 'b
and_then : ('a -> Decoder 'b) -> Decoder 'a -> Decoder 'b
succeed  : 'a -> Decoder 'a
fail     : String -> Decoder 'a
one_of   : List (Decoder 'a) -> Decoder 'a
path     : Decoder Path
glob     : Decoder Glob
duration : Decoder Duration
url      : Decoder URL
size     : Decoder Size
version  : Decoder Version

datetime : Decoder DateTime
ipv4     : Decoder IPv4
cidr     : Decoder CIDR
port     : Decoder Port
run      : Decoder 'a -> String -> Result String 'a
lines    : Decoder 'a -> String -> Result String (List 'a)
```

`Decoder a` is an opaque type. Running a decoder over a document is a
backend's job:

```ocaml
JSON.decode : Decoder 'a -> JSON -> Result String 'a
TOML.decode : Decoder 'a -> TOML -> Result String 'a
Args.parse  : Decoder 'a -> List String -> Result String 'a
```

`run` and `lines` read text that has no shape of its own, such as a
command's output. `run` reads the whole text as one value, and ignores the
space around it. `lines` reads one value per line:

```ocaml
Decode.run Decode.int $(git rev-list --count HEAD)    -- Ok 42
Decode.lines Decode.int "1\n2"                         -- Ok [1, 2]
```

See [Decoders](#decoders).

### `Args`

```ocaml
parse : Decoder 'a -> List String -> Result String 'a
read  : CommandLine 'a -> List String -> Result String 'a
help? : List String -> Bool
```

A command line is another boundary without types. wand reads it the same way
as the others: argv becomes a document, and a decoder reads it. There are no
combinators here. Every combinator in `Decode` already applies, including the
domain readers and the error that names the field.

```ocaml
type Opts(port : Port, timeout : Duration, config : Path)

Args.parse Opts.decoder (Proc.args ())
-- Ok (Opts(port = :8080, timeout = 30s, config = ./app.toml))
-- Error .port: expected Port, got "http"
```

`--port 8080` and `--port=8080` mean the same. With `=`, only the first `=`
splits, so a value can hold more. wand assumes that each flag takes a value. A
list of strings cannot show this one fact. Without the assumption,
`--message -5` and a flag with a positional argument after it have the same
shape. A flag with nothing after it is an error: `--config expects a value`.

The type states which flags take no value. A `Bool` field is a switch: it is
`true` when it is there, and a `Bool` field left out of the document reads
as `false`. A flag written twice replaces its value, so `--name a --name b`
is one name, written twice. A flag whose field is a `List` collects
instead. `Opts.parser` carries both facts, and `Args.read` takes it:

```ocaml
type Opts(host : String, tag : List String, verbose : Bool = false)

Opts.parser.spec   -- {tag = "repeated", verbose = "switch"}

Args.read Opts.parser (Proc.args ())
```

A flag that the spec calls repeated always holds a list. It holds one however
many times it was written, including none. A flag written no times holds
`[]`. It is not a missing field. An absent `Bool` reads as `false` for the
same reason.

`Args` supplies that reading. A JSON document that is missing a key is still
the error it was.

The usage line comes from the same type. A flag cannot be in the type and
missing from the line:

```ocaml
type Flags(port : Port = :8080, timeout : Duration = 30s, verbose : Bool = false)

IO.println_err "usage: probe-args %{Flags.usage} host"
-- usage: probe-args [--port :8080] [--timeout 30s] [--verbose] host
```

The type does not state the shape around the flags. Positional arguments
arrive under `_`. Nothing marks the field that reads them. So the trailing
`host` above is written by hand. See
[`examples/ports/probe-args.wand`](../examples/ports/probe-args.wand).

`--` ends the flags. Everything after it is positional, whatever it looks
like. This is the only way to pass an argument that begins with two dashes:

```ocaml
Args.parse (Decode.field "_" (Decode.list Decode.string)) ["a", "--", "--b"]
-- Ok(["a", "--b"])
```

`--help` is not a flag that a type declares. It asks a question about the
command line. It is not a value in the command line. The answer is a usage
line, not a record. So ask it before you read the arguments:

```ocaml
if Args.help? (Proc.args ())
then (IO.println "usage: probe %{Flags.usage} host"; Proc.exit 0)
else ...
```

`Args.help?` is false after `--`. A `--help` there is an argument like any
other.

`wand script.wand -- ...` already spends one `--` to hand the rest to the
script. A script's own separator is therefore the second one.
`wand script.wand -- -- --weird` gives the script `["--", "--weird"]`, and
`--weird` is a positional argument.

Reading a command line that asks for help, without answering it first, is an
error that says so: `--help expects a value; \`Args.help?\` answers it
instead`.

Only `--name` is a flag. One dash is not, which keeps `-5` an argument.
There are no short flags. A positional argument arrives under `_`:

```ocaml
Args.parse (Decode.field "_" (Decode.list Decode.string)) (Proc.args ())
```

`Proc.args ()` gives the arguments only. There is no program name to skip at
the front. bash has `$0` and C has `argv[0]`; wand has neither.

### `Test`

```ocaml
test               : String -> (Testing 'b 'a -> TestOutcome ! {Raise | 'e}) -> TestOutcome ! 'e
group              : String -> (Unit -> List TestOutcome ! {Raise | 'e}) -> TestOutcome ! 'e
with_shell         : List (String, String) -> (Unit -> 'a ! 'e) -> 'a ! 'e
with_shell_results : List (String, ShellResult) -> (Unit -> 'a ! 'e) -> 'a ! 'e
shell_calls        : (Unit -> 'a ! 'e) -> List 'b ! 'e
without_writes     : (Unit -> 'a ! 'e) -> 'a ! 'e
with_lines         : Path -> List String -> (Unit -> 'a ! 'e) -> 'a ! 'e
writes             : (Unit -> 'a ! 'e) -> List Path ! 'e
with_clock         : (Unit -> 'a ! 'e) -> (Duration, 'a) ! 'e
at                 : DateTime -> (Unit -> 'a ! 'e) -> 'a ! 'e
with_http          : List (String, HTTPResponse) -> (Unit -> 'a ! {Net | 'e}) -> 'a ! 'e
http_calls         : (Unit -> 'a ! {Net | 'e}) -> List URL ! 'e
with_lock          : (Unit -> 'a ! 'e) -> 'a ! 'e
with_lock_held     : (Unit -> 'a ! 'e) -> 'a ! 'e
lock_calls         : (Unit -> 'a ! 'e) -> List Path ! 'e
```

`without_writes` holds back every write of a file's contents, and `writes`
reports the paths of the same ones. The line is drawn at contents rather
than at the filesystem. Putting bytes at a path is held back, whether they
arrive as a string or as a stream and whether they replace, append or
publish. What is
about where a file is rather than what is in it -- `delete`, `delete_tree`,
`mkdir`, `rename`, `copy`, `copy_tree` -- still reaches the disk, and so
does taking a lock.

`with_lock` answers every acquire with the lock taken, and `with_lock_held`
with somebody else holding it, so both branches of a guarded script are
reachable from one process. `lock_calls` reports what a body would lock, in
order, and takes each one -- the question `shell_calls` asks of commands.

The handle that a test block receives carries `ok`, `not_ok`, `eq`,
`not_eq`, `raises` and `fail`.

The module a test file imports. See [Testing](#testing).

### `Option`

```ocaml
some?     : Option 'a -> Bool
none?     : Option 'a -> Bool
map       : ('a -> 'b ! 'e) -> Option 'a -> Option 'b ! 'e
and_then  : ('a -> Option 'b ! 'e) -> Option 'a -> Option 'b ! 'e
or_else   : (Unit -> Option 'a ! 'e) -> Option 'a -> Option 'a ! 'e
default   : 'a -> Option 'a -> 'a
get!      : Option 'a -> 'a ! {Raise}
to_result : 'a -> Option 'b -> Result 'a 'b
```

`Option 'a` is a built-in generic type: `None | Some 'a`. Its name and its
two constructors need no import. The module holds the functions over it.
Calling one of those needs `import Option`, like any other module.

`Option` says that a value can be absent. `Result` says that an operation
ran and can have failed, and it carries the reason. The two do not mix. Pipe
one into something that expects the other, and you get a type error.

```ocaml
Map.get "k" m |> unwrap        -- Result 'a Int and Option Int are not
                               --   the same type
```

`Option.to_result` is the bridge. Write it where a script decides that
absence now counts as a failure:

```ocaml
Map.get "k" m |> Option.to_result "no such key"   -- Result String 'a
```

`Result.to_option` crosses back, where the reason has nowhere to go.

---

### `Result`

```ocaml
to_option : Result 'b 'a -> Option 'a
reason    : Result 'b 'a -> Option 'b
ok?       : Result 'b 'a -> Bool
error?    : Result 'b 'a -> Bool
map       : ('a -> 'b ! 'e) -> Result 'c 'a -> Result 'c 'b ! 'e
and_then  : ('a -> Result 'c 'b ! 'e) -> Result 'c 'a -> Result 'c 'b ! 'e
map_error : ('a -> 'b ! 'e) -> Result 'a 'c -> Result 'b 'c ! 'e
flatten   : Result 'b (Result 'b 'a) -> Result 'b 'a
default   : 'a -> Result 'b 'a -> 'a
get!      : Result String 'a -> 'a ! {Raise}
```

`Result 'b 'a` is built in: `Ok v` and `Error e`, with the error type first.
Matching one is the usual way to deal with it and stays the usual way — these
are for what a match cannot say more briefly.

`to_option` drops the reason, which is the point: it is for a caller with
somewhere to put "no value" and nowhere to put "because". `Map.get`,
`List.get` and `Env.get` are each written with it. `reason` is the other
side, for a caller that wants the "because" and not the value.

`ok?` and `error?` are the same question either way, so the failing branch can
be the one a script is written around, and so either can be handed to
`List.filter` without brackets.

`map` applies a function to the value, `map_error` to the reason, and
`and_then` applies a function that returns a `Result` of its own. A run of
them stays one `Result` deep and stops at the first failure, so none of the
steps writes an arm for a failure that already happened:

```ocaml
let read path =
  JSON.read_file path |> Result.and_then (JSON.decode Release.decoder)
```

`flatten` turns `Result 'b (Result 'b 'a)` into `Result 'b 'a`. `Par.map`
returns one `Result` per item, so work that returns a `Result` comes back
with two.

`default` returns the value, or a given fallback if it failed. `get!`
returns the value, and raises the reason if it failed. A script uses it to
write the `!` half of its own pair:

```ocaml
let port_of s = if s == "" then Error "no port given" else Int.of_string s
let port_of! s = Result.get! (port_of s)
```

### `Wand`

```ocaml
format      : String -> Result String String
format!     : String -> String ! {Raise}
check       : String -> Checked
check_file  : Path -> Result String Checked ! {FS.Read}
check_file! : Path -> Checked ! {FS.Read, Raise}
check_at    : Path -> String -> Result String Checked ! {FS.Read}
check_at!   : Path -> String -> Checked ! {FS.Read, Raise}
load        : Loader 'a -> Path -> Result String 'a ! {FS.Read}
load!       : Loader 'a -> Path -> 'a ! {FS.Read, Raise}
limit       : Limits -> (Unit -> 'a ! 'e) -> Result String 'a ! 'e
cost        : (Unit -> 'a ! 'e) -> ('a, Int) ! 'e
version     : Version
```

The language's own tools, as functions. `format` is `wand f` and `check` is
`wand t`, for a program that writes wand or checks it.

`format` formats source as `wand f` does. A generator formats what it
writes, so its output is what `wand f` writes, and `wand f` leaves the file
as it is. `format!` raises, and `format` gives an `Error`, when the source
does not parse.

`check` checks source as `wand t` does, and gives the answer as values:

```ocaml
type Diagnostic(severity: String, code: String, file: String, line: Int, col: Int, message: String)
type Hole(line: Int, col: Int, type: String)
type Checked(diagnostics: List Diagnostic, holes: List Hole, type: Option String, effects: List String)
```

`diagnostics` holds the errors and the lint warnings, with the fields that
`wand t --json` writes. `holes` holds each `?` and the type that belongs
there. `type` is the type of the source, of its last expression or `Unit`,
and `None` when the source has an error:

```ocaml
(Wand.check "import List\nList.fold_left ? 0 [1, 2, 3]").holes
-- [Hole(2, 16, "Int -> Int -> Int ! 'e")]
```

`effects` is what the source performs, each label as a `uses` line writes
it, and empty when the source has an error. It counts what a closure could
do as well as what runs, as the manifest check does, so a program that
checks code before it trusts it can read the answer rather than the text of
an error:

```ocaml
(Wand.check "let x = $(git status)").effects
-- ["Shell(git)"]
```

The source is read as a file is, so it imports what it uses. `check` reads
no files, so it can import the standard library and nothing else. An import
of a file is an `E-IMPORT` diagnostic. `check` cannot fail: a source with
errors is an answer, not a failure, so there is no `check!`.

`check_file!` is `wand t` for one file, with what the file imports. It reads
the file as `FS.read_file!` does, so a trace shows the read. A file that
cannot be read raises, and `check_file` gives an `Error`. To check a
directory, list its files, for example with `FS.glob`, and check each one.

`check_at!` checks text that is not on disk, as the file at a path would
be checked. What it imports is read from beside the path, and what the
check finds names the path. An editor checks a buffer this way before it
saves it, since a buffer's relative imports only resolve where it will
live:

```ocaml
Wand.check_at! ./rooms/hall.wand buffer   -- `import ../std/room` resolves
```

These functions read source and give an answer, and none of them runs it.
A `String` does not become a running program, as it does not become a
`Command`, so a manifest still says everything a script can do.

`load!` is the one that runs source: a file, as a module of the interface
its loader names, and only a file that checks, implements that interface,
and performs no more than its members allow. See Loading a module at run
time, under Interfaces.

`limit` runs a function under a budget, for a program that runs code it
did not write -- a plugin, a user's rule -- and must not hang on it:

```ocaml
type Limits(steps: Int = 100000, depth: Int = 1000)

Wand.limit (Wand.Limits(steps = 1000)) (fn () -> List.length (List.range 1 100000))
-- Error("ran out of steps after 1000")
```

A step is one position the evaluator passes. Builtins whose output grows
with their input -- `++`, `String.repeat`, `List.range`, `JSON` -- take
steps for its size before they build it, so a limit bounds memory as well
as time. `depth` bounds how deep calls nest. Running out gives an `Error`
naming the limit, and a `try` inside the function cannot catch it. A raise
inside the function passes out as a raise, and what it may perform is
unchanged. An inner limit gets the smaller of its own and what is left of
the outer one, and its steps count against the outer one, as do the steps
of fibers started inside it.

`cost` runs a function and gives its value with the steps it took.
Statements in brackets, `(a; b)`, take the same steps as the same
statements written as a block, so `wand f` does not change the count.

`version` is the version of the wand that runs the script.

---

## Testing

The `Test` module gives each test a handle, `t`. It carries `ok`, `eq` and
`raises`:

```ocaml
let {test} = import Test

test "add" (fn t -> t.eq 4 (2 + 2))
test "some" (fn t -> t.ok (Option.some? (Some 1)))
test "get! out of bounds raises" (fn t -> t.raises (fn () -> List.get! 9 [1, 2, 3]))
```

- `t.eq expected actual` — passes if the two are equal. The value under test
  goes last, as it does in every wand function, so it pipes:

  ```
  t.eq 4 (2 + 2)
  (2 + 2) |> t.eq 4
  ```

  A failure reads `expected 4, got 5` in both forms. `got` names the code
  under test.
- `t.ok cond` — pass if `cond` is `true`.
- `t.fail why` — fails, and says why. Use it where the test itself went
  wrong, and not where a value differs: an `Error` you did not expect, a
  pattern that should not have matched, a setup step that did not hold.

  ```
  match Args.parse Opts.decoder args with
  | Ok o    -> t.eq :8080 o.port
  | Error e -> t.fail e
  ```

  A failure reads `label: why`. The reason travels with the name of the
  test. wand does not compare it against a value.
- `t.raises thunk` — passes if a call to `thunk ()` raises. `thunk` must be
  a function with no argument, `fn () -> ...`. Do not give the expression
  itself. wand evaluates arguments eagerly, so `t.raises (List.get! 9 xs)`
  raises while it evaluates the argument, before `t.raises` runs.

`let {test} = import Test` binds the one name that the file uses without a
prefix. Add `import Test` beside it, and the other helpers arrive under
`Test.`. Each import brings in what it names, and nothing more.

Put parentheses around the `fn` argument of each `test` call:
`test "x" (fn t -> ...)`. wand does not yet accept a bare `fn` as the last
argument of an application.

### Child tests

`group` runs child tests that share a label and whatever its body binds:

```ocaml
let {test, group} = import Test

group "the report" (fn () ->
  let lines = String.lines (build_report ()) in [
    test "has a header" (fn t -> t.eq "# Report" (List.head! lines)),
    test "is short" (fn t -> t.ok (List.length lines < 40))
  ])
```

wand prints each child under the path of labels that led to it, as in
`ok   the report / has a header`. Groups nest to any depth, because a `group`
is one more child in the list.

The body is ordinary code. So there is no `before` or `after` machinery to
learn:

- Setup is the code above the list. It runs once, and every child shares its
  bindings. A value cannot change, so one child cannot affect another
  through it.
- Teardown is a bracket around the list: `with (FS.temp_dir ()) as dir ->
  [...]`. It releases however the body ends, as it does in any script.
- Mocks wrap the children like any other code:
  `group "pushes" (fn () -> Test.with_shell mocks (fn () -> [...]))`.
- Per-child setup, where each test wants fresh state, is a function:

  ```
  let with_scratch label f =
    test label (fn t -> with (FS.temp_dir ()) as dir -> f t dir)
  ```

A raise in the body is a broken setup, not a failed child. wand reports it
as one failure of the group, under the label of the group. It does not invent
the children that did not run. A raise inside a child is the failure of that
child. Its siblings still run.

Run test files with `wand s`:

```sh
wand s                       # every test_*.wand at or below the current directory
wand s scripts/              # every test_*.wand under scripts/
wand s test_deploy.wand      # just this one
```

Name a test file `test_*.wand`. Put the tests of a script beside the script:
`deploy.wand` and `test_deploy.wand` in one directory. The prefix sorts every
test together, away from the code under test. With no argument, `wand s`
searches from the directory you are in, so you edit a script and run its tests
without a path. `wand s` does not search `_build`, `_opam`, `.git` or
`node_modules`, and it does not walk into a symlinked directory — a run
covers what the tree holds, not what a link points at. A directory you name
on the command line is searched whatever it is, and so is a file you name,
whatever it is called.

wand prints each call to `test` as `ok   <label>` or as `FAIL <message>`. A
test whose body raises outside `t.raises` is the failure of that test:
`label: raised: <why>`. The rest of the file still runs. `wand s` exits
non-zero if a test failed, or if a file had a lex, parse or type error.

---

### Testing code that touches the outside world

The risky part of a script is what reaches outside it. A handler can stand
in for exactly that. `Test` covers the common cases, so a test does not write
a handler by hand:

```ocaml
Test.with_shell [(fragment, output), ...] thunk          -- answer commands from a table
Test.with_shell_results [(fragment, result), ...] thunk -- answer `$?()` with whole results
Test.shell_calls thunk                                  -- the commands it would run
Test.without_writes thunk                               -- swallow every content write
Test.writes thunk                                       -- the paths it would write
Test.at instant thunk                                   -- pin what `Clock.now` answers
```

`with_shell` and `shell_calls` answer a command run either way: `$(cmd)`
gets the output, and `$?(cmd)` gets it as the `stdout` of a `ShellResult`
that exited zero. A test of a failure path supplies the whole result:

```ocaml
test "a red build stops the gate" (fn t ->
  t.eq
    [("test", false)]
    (Test.with_shell_results
      [("dune test", ShellResult(stdout = "", stderr = "", code = 1))]
      (fn () -> gate ())))
```

A command the table misses exits zero with no output.
`$(cmd)` is not intercepted there, because a failure there is a raise and
not a value; nest `with_shell` around it for a body that uses both forms.

Given a deploy that pushes and rewrites a config:

```ocaml
let deploy () =
  let version = $(git describe --tags) in
  let () = FS.write_file! /etc/app/config.toml "version = \"%{version}\"\n" in
  let _ = $(rsync -a ./build/ web@host:/srv/app) in
  "deployed %{version}"
```

Handlers compose, so a script touching two families needs both, nested:

```ocaml
let sealed thunk =
  Test.with_shell [("git describe", "v2.1.0")] (fn () -> Test.without_writes thunk)

test "runs to completion without the network" (fn t ->
  t.eq (sealed deploy) "deployed v2.1.0")

test "pushes exactly once" (fn t ->
  let cmds = Test.shell_calls (fn () -> Test.without_writes deploy) in
  t.eq (List.length (List.filter (fn c -> String.contains? "rsync" c) cmds)) 1)

test "the config was never written" (fn t ->
  let _ = sealed deploy in
  t.eq (FS.exists? (Path.of_string "/etc/app/config.toml")) false)
```

The last line is the point. The script ran, and nothing happened.

---

## Comments

A comment starts with `--` and runs to the end of the line. That is the
whole form:

```ocaml
-- this is a comment
let x = 1     -- so is this
```

A comment reads no brackets, so pasted text survives whatever it holds —
including the `*)` that a shell `case` arm writes.

Documentation is a run of comment lines directly above a definition. `wand
d` prints it, and so does an editor on hover:

```ocaml
-- Whether a command succeeded: its exit code is zero.
--
-- `$?(cmd)` gives a `ShellResult`, and the first thing a script asks of one
-- is whether it worked.
let ok? (r: ShellResult) = r.code == 0
```

Each line stands alone, the lines are consecutive, and the last one sits on
the line above the definition. So a comment after code documents nothing,
and a blank line ends the run — which is how a file header stays a file
header.

### Examples in a doc string

A line that opens with the session's prompt is an example, and the lines
under it are what it produces:

```ocaml
-- Keep only elements satisfying a predicate.
--
-- >> List.filter (fn x -> x >= 2) [1, 2, 3]
-- [2, 3] : List Int
let filter _ [] = []
let filter p [h :: t] = if p h then h :: filter p t else filter p t
```

`wand d <name>` prints the signature, then what the function performs, then
the doc:

```console
$ wand d JSON.read_file
JSON.read_file : Path -> Result String JSON ! {FS.Read}
performs FS!read_file
Read and parse a JSON file.  Returns Ok JSON or Error message.
```

The `performs` line is the one a handler case needs. A signature carries the
*label* — `{FS.Read}` — and a label covers a dozen operations, so the type
alone does not say what to intercept or what a test should mock. It is also
where the naming rule stops holding: `JSON.read_file` performs
`FS!read_file`, not `JSON!read_file`. A function that performs nothing has
no such line.

For a type, `wand d` prints its declaration, as `wand f` writes one, and
then its doc. A record shows its fields with their types and defaults, and
a type with constructors shows each one. A constructor shows the type it
belongs to. A bare name that only a module declares says how to write it:

```text
$ wand d ShellResult
type ShellResult(stdout: String, stderr: String, code: Int)
What `$?(...)` and `Shell.query` give, and `Shell.close`: ...

$ wand d Sha256
Hash.Sha256 is a constructor of Hash.Algorithm
type Algorithm = Sha256 | Sha512 | Sha1 | Md5
declared in Hash: write Hash.Algorithm, Hash.Sha256, Hash.Sha512, Hash.Sha1, Hash.Md5
```

This works for the built-in types, the stdlib's, and the types of a file
that `--load` names.

`wand d --index` prints every module's members with their signatures, in one
listing — the answer `wand d <Module>` gives, for each module in turn. It is
the whole of the standard library's surface in 590 lines, which is what a
reader who does not know the library yet needs in front of them:

```console
$ wand d --index | head -3
Args.help? : List String -> Bool
Args.parse : Decoder 'a -> List String -> Result String 'a
Args.read  : CommandLine 'a -> List String -> Result String 'a
```

The colons line up within a module and the column resets at the next. Not
across the listing: names run from 8 to 23 characters, so one column would
pad every short line by fifteen spaces.

A member that answers to an [interface](#interfaces) says so after its type,
in square brackets:

```console
$ wand d Int
Int.abs        : Int -> Int
Int.between?   : Int -> Int -> Int -> Bool [Ord]
Int.clamp      : Int -> Int -> Int -> Int [Ord]
Int.max        : Int -> Int -> Int [Ord]
Int.max_value  : Int
Int.min        : Int -> Int -> Int [Ord]
Int.min_value  : Int
Int.of_string  : String -> Result String Int
Int.of_string! : String -> Int ! {Raise}
Int.pow        : Int -> Int -> Int ! 'e
```

Square brackets because round ones are type application — `Int (Ord)` is how
`List Int` is written, so a reader copying the type into an annotation could
take the interface for a last argument. A `[` never appears in a wand type.
Two interfaces are `[Comparing, Ord]`. A single member carries the same mark
on its signature:

```console
$ wand d Int.max
Int.max : Int -> Int -> Int [Ord]
The larger of two Ints.

>> Int.max 3 7
7 : Int
```

`--json` gives the same listing as an array of `{name, type, implements}`,
where `implements` is null for a member that answers to nothing, and
`--load` adds a file's own names to it. It takes no name, since it lists
them all.

`wand d -x <name>` prints the doc with its examples run where they stand, so
what each one produces now sits where the file says it should. `wand d -t`
asks the other question: it reports only what does not hold, says nothing
when everything does, and exits non-zero if anything does not. Either takes
a module name and covers every name in it.

The standard library's own are a CI gate — `tools/check_docs.wand`, which is
`-t` over every module — because an example is read by someone deciding how
to call a function, and a wrong one is read with the same trust as a right
one.

An expression too long for one line carries on under the continuation
prompt, as it would in a session:

```ocaml
-- >> with FS.temp_dir "ex_" as d ->
-- ..   (let f = Path.join d ./x; FS.write_file! f "hi"; FS.read_file! f)
-- "hi" : String
```

The examples of one doc string run in order, in one session, so a name bound
by one is there for the next. A prompt with nothing under it claims nothing
and is not checked — which is how one example sets up another:

```ocaml
-- >> let counts = {a = 1, b = 2}
-- >> Map.get "a" counts
-- Some(1) : Option Int
```

---

## Style for scripts

Everything in this manual parses anywhere. `examples/` and `demos/` use a
small dialect on purpose, for a reader who comes from the shell and not from
ML. The standard library uses the full language, because the compiler team
writes it and reads it. A script does not have to.

- **One statement per line.** A newline ends a statement, at the top level
  and inside a block alike. Code needs no terminator and no `let () =`. Do
  the thing, then do the next thing. A line indented past the statement above
  it continues that statement instead, as does a line that starts with an
  operator. See [Sequencing](#sequencing).

- **Sequence with `;` in parentheses inside a body.** A function body is one
  expression. So put several statements in parentheses and separate them with
  `;`. See [Sequencing](#sequencing):

  ```
  let backup_all! dest = (
    FS.mkdir! (Path.of_string dest);
    List.each (fn p -> backup_one! dest p) (FS.glob ./*.wand)
  )
  ```

- **Name a value with a `let` in the block, not with a nested `let ... in`.**
  A `let` before a `;` binds for the rest of the block, so two names cost no
  indentation. Keep `let ... in` for naming a value that one expression
  uses. `let () = e1 in e2` still works and still typechecks; the `;` form
  says the same thing without asking the reader what `()` binds. `wand f`
  makes the first half of this rule for you -- a binding whose body is a
  block comes back with the `;` -- and leaves the second to you, because
  `let () =` says something about `e1` that `;` does not.

- **Keep the work in a function where the file is imported.** An import
  runs a file's bindings and not its statements, so a script another file
  imports puts what it does in a function and calls it in a statement. See
  [What an import runs](#what-an-import-runs). A script nothing imports
  needs no such thing and reads as statements from top to bottom.

- **Prefer `match` to several equations.** Two definitions with different
  patterns are legal. The standard library uses that form, as in
  `let failed? (Error _) = true` and `let failed? (Ok _) = false`. A script
  writes one definition and matches:

  ```
  let failed? r =
    match r with
    | Error _ -> true
    | Ok _ -> false
  ```

---

## REPL and CLI

### Running scripts

```sh
wand script.wand          # run a script
wand script.wand arg1     # pass arguments (available via Proc.args)
wand script.wand -- arg1  # everything after -- is the script's, whatever it looks like
wand github.com/you/tool/cli arg1  # a script in a package wand.pkg requires
```

A script named by URL is described in
[Running a script by URL](#running-a-script-by-url).

```sh
wand script.wand --lint            # report the lint findings, then run it
wand script.wand --strict          # a violation is a failure, and does not run
```

A lint is not a type error and not a compiler error: a file that earns one
still runs correctly by the language's own rules. So a plain run does not
lint, and `--lint` is how the verdict is asked for on the way to running.
The findings go to stderr, which leaves stdout the script's.

`--strict` asks for the findings and makes them a condition of running, so
it implies `--lint`: a violation is reported and the script does not run.
Advice does not stop it -- `A-USES1` says a manifest is wider than the file,
which is imprecise rather than unsafe. The two together are one shape for
each end of a script's life: `wand t --strict` while writing it, to clear
everything, and `wand deploy.wand --strict` where it runs, to refuse a file
that has drifted.

`--dry-run`, `--trace`, `--lint` and `--strict` are wand's own wherever they
appear before a `--`, so `wand deploy.wand --dry-run` rehearses. A script
that takes an argument of the same name needs the terminator:
`wand deploy.wand -- --dry-run` runs for real and hands the flag on.

### What a rehearsal does

`--dry-run` withholds every change and reports it. It runs every read, so
the script takes the path it would really take.

**It remembers what it withheld.** A script that writes a file and reads it
back reads what it wrote:

```console
$ wand --dry-run publish.wand
would create temp directory: build_ -> $TMPDIR/wand-dry-run-8b792a81c04d6e3f-dir
would write: $TMPDIR/wand-dry-run-8b792a81c04d6e3f-dir/manifest.json (214 bytes)
read: $TMPDIR/wand-dry-run-8b792a81c04d6e3f-dir/manifest.json
would delete recursively: $TMPDIR/wand-dry-run-8b792a81c04d6e3f-dir
```

The write went nowhere. The directory's name is new each run, under
`$TMPDIR`, so no one else can hold it first. The read after it answered from
what the write would have put there, so the script ran to the end and the whole plan was
reported. Writes, appends, deletes, renames, copies, directories, the stream
sinks, and `Env.set` all work this way, and every read consults them:
`read_file`, `stream_lines`, `exists?`, `file?`, `dir?`, `size`, `mtime`,
`list_dir`, `glob`, `Hash.file`, `Env.get`. A path the rehearsal did not
touch is read from the disk as it is.

Nothing is written. The memory is the program's, and it goes when the
program does.

Four things stay different from a real run, and no rehearsal can close them:

- **A withheld command changes nothing a read can see.** `$(cp a b)` is
  reported and not run, so no read finds `b`. wand cannot model what a
  subprocess would have done. A command withheld this way answers `""`.
- **Only the script's own changes are remembered.** The disk is read as it
  is now, so a rehearsal beside something else writing is not a prediction.
- **`mtime` of a file the rehearsal wrote is when it wrote it.** Nothing
  else could be true.
- **Permissions and ownership are not modelled.** A rehearsal answers about
  contents and existence.

**A command that only reads can run.** A script often asks the world a
question before it decides what to change, and a withheld command answers
`""`, so the rehearsal takes a path the real run never would. Run such a
command with `Shell.inspect!` (or `Shell.inspect`). It is `$(...)` in a real
run, and a rehearsal runs it too and says so:

```console
$ wand --dry-run deploy.wand
ran (inspect): kubectl config current-context
would run: kubectl apply -f web.json -> ""
```

The name is the script's promise that the command changes nothing. wand
cannot see what a subprocess does, so it takes the promise. Use `inspect`
only for a read. A command known to change things, such as `kubectl apply`,
`git push` or `rm`, is a `V-SHELL3` violation there, unless it is a kubectl
command with `--dry-run=server` or `--dry-run=client`, and a command whose
words only the run decides is an `A-SHELL2` advisory, because nothing could
check it.

Two things happen for real, and each says so on the line that reports it.
`FS.lock` takes the lock, so a rehearsal cannot run beside a real one; a
waiting acquire does not wait. And `Proc.exit n` ends the rehearsal with `n`,
because a run ends there too — carrying on would report writes a run would
never reach:

```console
$ wand --dry-run deploy.wand
would write: ./build/stamp (12 bytes)
exit: 1 (the rehearsal ends here, as a run would)
```

`--trace` is a real run that reports. It withholds nothing and remembers
nothing.

A script can also run itself, with a shebang line and the executable bit:

```ocaml
#!/usr/bin/env wand
uses {IO}
import IO
IO.println "hello"
```

```sh
chmod +x deploy.wand
./deploy.wand
```

#### The compile cache

To load a module is mostly to infer types. On a module with 200 definitions,
that is 5.7 ms of 7.2 ms. So wand keeps the types of a module between runs.

The key of an entry is a hash of the source of the module, and of everything
it imports, at every depth. So an entry for a file that has changed is
unreachable, not merely out of date. The key also covers the binary: its
version, its size and its mtime. The types of a module come from the builtins
as much as from its source. Without that, a builtin with a new signature would
leave each hash correct and each cached type wrong. You never clear the cache,
and there is no timestamp to be wrong about. An entry that wand cannot read is
a miss, not an error.

```sh
WAND_CACHE=0 wand script.wand    # ignore it, and write nothing
```

`0`, `false`, `no` and `off` turn it off. No value, or any other value,
leaves it on. The name of the switch says what it controls, not what it
prevents. So no value reads one way and behaves the other way.

The cache costs the first run of a script a little, and saves each run after
it. A script that imports six stdlib modules goes from 16.2 ms to 12.1 ms. A
script that imports a module with 200 definitions goes from 16.5 ms to
10.9 ms.

#### Environment

| | |
|---|---|
| `WAND_CACHE` | `0`/`false`/`no`/`off` disables the compile cache |
| `WAND_CACHE_HOME` | the cache directory itself |
| `XDG_CACHE_HOME` | a parent for it; wand uses `$XDG_CACHE_HOME/wand` |
| `WAND_STDLIB` | a standard library to use instead of the built-in one |
| `WAND_MAX_CALL_DEPTH` | how deep calls may nest before a run is refused (default 1,000,000) |

The cache goes in the first of these that is set: `WAND_CACHE_HOME`, then
`$XDG_CACHE_HOME/wand`, then `~/.cache/wand`. On Windows it goes in
`%LOCALAPPDATA%\wand\cache`, because Windows keeps nothing in `~/.cache`.

A call with work waiting on it keeps a stack frame; a call in tail position
does not. So a tail-recursive loop runs to any depth, and nesting calls
without end runs out of stack. That used to kill the run with
`Fatal error: exception Stack overflow`, which cannot be caught: a handler
that matches it hangs rather than unwinds, because the handler's own guard
runs on the stack that just ran out. wand bounds the depth instead, and
refuses with an error a script can catch.

The default bound is above what any measured run reaches. Lower it where the
stack is smaller than usual -- under a small `ulimit -s`, say -- because a
bound above what the stack can carry never fires and the crash comes back.

The standard library is compiled into the binary. So wand runs the same way
from any directory, and a `stdlib/` folder is only a folder. `WAND_STDLIB`
replaces the whole library. A `List.wand` in the directory that it names is
then `List`. Use it to work on the standard library itself, where a built
binary must run against sources on disk.

An empty value counts as no value in each variable here. An empty value
nearly always comes from a shell that interpolated something empty.

### Interactive session

```sh
wand i                    # start session
wand i --load utils.wand  # start with a file preloaded
```

Inside the session:

```text
>> 1 + 2
3 : Int

>> let double x = x * 2
double : Int -> Int

>> double 21
42 : Int

>> List.map double [1, 2, 3]
[2, 4, 6] : List Int
```

This helps the REPL and the one-shot commands. It does not help a script.
See "Standard library modules" under "Imports" above for the list of modules
that wand loads for you. A script that you run with `wand file.wand` always
needs an `import`.

Special commands:

| Command | Long form | Description |
|---|---|---|
| `:c` | `:clear` | Clear the screen |
| `:d [name]` | `:doc` | With no name, list the session's bindings and modules. A module answers with its members and their signatures, as `wand d <Module>` does. A member answers with its doc string |
| `:e [name]` | `:edit` | Open a definition in `$EDITOR` |
| `:h` | `:help` | List these commands |
| `:l <path>` | `:load` | Load a `.wand` file into the session |
| `:r` | `:reload` | Reload the last loaded file |
| `:s` | `:reset` | Clear the screen and all session bindings |
| `:t <expr>` | `:type` | Show type without evaluating |
| `:x` | `:exit` | Exit interactive mode |

The REPL finds multi-line input for you. These keep an entry open: a bracket
that does not close, a trailing `->`, `=`, `|` or `,`, and a keyword with
nothing after it (`then`, `else`, `in`, `with`, `and`). Inside an entry that
already spans lines, a `let` equation that still waits for its `in` or its body
keeps it open too. A blank line submits what you have entered.

History is saved to `~/.wand_history` between sessions.

### One-shot commands

```sh
wand d "List.map"                     # show doc string
wand d -x "List.map"                  # print the doc with its examples run
wand d -t List                        # check a module's examples; silent if right
wand d --index                        # every module's members, with signatures
wand d --json "List.map"              # the same, as JSON for tools
wand -e "1 + 2"                       # evaluate and print result
wand --load config.wand -e "host"     # evaluate in context of a file
wand f script.wand                    # format a file in place
wand f stdlib/*.wand                  # format multiple files in place
wand h                                # show all commands
wand h e                              # help for a specific command
wand s                                # run every test_*.wand from here down
wand s test_deploy.wand               # run named test files
wand s --json                         # per-test results as JSON, for tools
wand t script.wand                    # typecheck one file
wand t . scripts                      # typecheck every .wand file in a tree
wand t --effects .                    # what each file reaches, as data
wand t --expr "List.map"              # typecheck an expression
wand d                                # list all names and modules in scope
wand d List                           # list one module's members
wand d --json List                    # the same, as JSON for tools
wand v                                # print the version, as `wand 0.1.0`
```

Each subcommand has a full-word alias: `d`/`doc`, `e`/`eval`, `f`/`fmt`, `h`/`help`, `i`/`interactive`, `s`/`test`, `t`/`type`, `v`/`env`, `V`/`version`.

### Lints

`wand t` reports lint findings with the type. Each finding carries a rule ID.
The prefix says what the rule does to your build. A `V-` rule reports a
violation, and `--strict` makes it an error. An `A-` rule is advisory. It stays
a warning, however you run wand.

A rule must be decidable before it can be must-fix. Decidable does not make
it must-fix. A rule can be exact and still advisory, when a failed build would
punish the safer choice.

| Rule | Fires when |
|---|---|
| `V-PRED1` | a `?`-named function returns something other than `Bool` |
| `V-PRED2` | a `?`-named function also carries an `is_` prefix, which says predicate twice |
| `V-PRED3` | a function that returns `Bool` is not named with `?`, and cannot raise |
| `V-OR1` | a `Result`'s error side is `Unit`, so a failure reports no reason |
| `V-BANG1` | a function that can raise is not named with `!` |
| `V-BANG2` | a `!`-named function cannot raise |
| `V-NAME1` | a signature exposes a parameter whose name ends in `_` |
| `V-DROP1` | a statement's value is a `Result` nothing reads, so a failure is lost |
| `V-DROP2` | a statement's value is a `TestOutcome` nothing reads, so the test cannot fail |
| `V-DROP3` | a statement's value is a function nothing calls, so it does nothing |
| `V-IMP2` | an import binds nothing the file mentions, so it does nothing — drop the line |
| `V-MOD1` | an import binds a module to a name in lower case — a module is named in upper case, as the standard library's are: `let Utils = import ./utils`, or a file named `Utils.wand` |
| `V-SHADOW1` | a top-level name is bound twice in one file, so which value the name means depends on the line it is read from — rename one of them |
| `V-CLOCK1` | a length of time is measured by subtracting two readings of `Clock.now`, which a clock step spoils — wrap the work in `Clock.timed` |
| `A-SHELL1` | a `$()` holds a shell pipeline of three or more operators |
| `V-SHELL1` | the manifest narrows `Shell` to named binaries, but a command word is decided at run time, or a `%!{...}` splice can add words and commands |
| `V-NET1` | the manifest narrows `Net` to named hosts, but a request is built with a host decided at run time |
| `V-SHELL2` | a command runs on to a second line, which starts a second command |
| `V-SHELL3` | `Shell.inspect` runs a command known to change things, such as `kubectl apply` or `rm`, which a rehearsal would run for real — run it with `$(...)` |
| `V-SHELL4` | a `%!{...}` splice reads a value that is not a `String`, such as a `Path`, as shell source — write `%{...}`; `wand t --fix` changes it |
| `A-SHELL2` | `Shell.inspect` runs a command whose words are decided at run time, so nothing checked that it only reads |
| `V-CTOR1` | a `match` arm names bare a constructor that another type in scope shares — write the type, as in `PullPolicy.Always`; `wand t --fix` writes it |
| `A-IF1` | a `match` has only the arms `true` and `false` — write `if`, or `unless` where the `true` arm is `()` |
| `V-ARM1` | one of the patterns of a `match` arm matches nothing that the patterns before it leave, so it never runs the arm — take it out |
| `V-BIDI1` | a bidirectional control character is in a string or comment — it reorders the glyphs around it, so the source reads one way and runs another; take it out, or write it as an escape where the text needs it |
| `A-BIND1` | a `let _ =` binds a value that is `Unit`, so the binder dismisses a failure that is not there — write the statement on its own, sequenced with `;` where it sits in a body |
| `A-USES1` | a manifest permits an effect the file does not use, or a binary no command runs |
| `V-USES2` | a file performs effects and declares no manifest |

A name carries one ending. `has_example?!` does not parse, so a function that
returns `Bool` and can raise has no name that answers both conventions. The
`!` wins, and `V-PRED3` stays quiet: the risk is what a caller has to see, and
`V-BANG1` says the same thing from the other side.

`V-IMP2` reads the file and nothing else. An import binds names. Either the
file mentions one of them below, or it mentions none.

An import also brings its module's types and their constructors. This file
does not record which module a type came from. So the rule says nothing about
any import in a file that mentions a type or constructor that it did not
declare and that wand does not build in. The fix deletes a line, and a rule
that deletes cannot guess.

`V-SHADOW1` is about reading, not running. A second `let` of the same name
does not assign to the first: it binds a new value, and anything that closed
over the earlier one goes on reading it.

```ocaml
let limit = 100
let check = fn n -> n < limit     -- reads 100, and always will
let limit = 500                   -- V-SHADOW1: a second `limit`
```

`check` answers against `100` even below the second line. The rule fires on
the second binding, because the first is not dead — that is the point. It
carries no fix: the correction is a name, and only the author has one. A
binding named `_` is exempt, and a name bound inside a function shadows
freely; this is about the top level of a file, where the two bindings can be
hundreds of lines apart. For an import, a name bound twice is an error; see
[One name, one import](#one-name-one-import).

`V-DROP1` catches a bug, not a habit:

```ocaml
FS.write_file /etc/app.toml config      -- the Result goes nowhere
IO.println "deployed"                   -- and this prints either way
```

The write can have failed. The script then says that it deployed, and it
exits 0. Match the `Result`, or call `write_file!` and let it raise, or bind it
to `_` if the failure does not matter. `let () = FS.write_file ...` is a type
error for the same reason. This rule catches the shape that says nothing either
way. wand leaves other values alone. To discard a `String` is what a command
run for its effect looks like.

`V-DROP2` is the same mistake with a worse end. A test block answers with one
outcome. So a sequence of assertions discards each one but the last:

```ocaml
test "parses" (fn t -> (t.eq 1 got_a; t.eq 2 got_b))
```

wand throws `t.eq 1 got_a` away, and the test reports a pass however that
first assertion went. Return the one outcome that the block answers with. Or
give each assertion its own `test`, and share the setup with `group`:

```ocaml
group "parses" (fn () -> let doc = parse! source in [
  test "a" (fn t -> t.eq 1 (field_a doc)),
  test "b" (fn t -> t.eq 2 (field_b doc))
])
```

`wand s` refuses a file that this rule fires on. It does not print a verdict
that it does not have. A run that discards its assertions cannot answer the
question you asked.

`V-DROP3` is a statement whose value is a function. A missing argument makes
a function, not an error, so a call that is short of one argument does
nothing:

```ocaml
let log! (label: String) (n: Int) = (IO.println "%{label}: %{n}"; n)

let count! n =
  log! "found"      -- V-DROP3: log! waits for its Int, and nothing gives it one
  n
```

Give the call the arguments it is missing. The same rule catches a script
that ends with `main!` and not `main! ()`, which runs nothing. There,
`wand t --fix` adds the `()`.

```sh
wand t --strict script.wand       # violations become errors (exit 1)
wand t --json script.wand         # diagnostics as JSON, for tools
wand t --fix script.wand          # apply the fixes the findings carry
```

### Every unbound name at once

A failing typecheck reports one error, and stops. An unbound name is the
exception: the check records it, gives the name a fresh type variable, and
carries on, so every unknown name in the file comes back from one run.

```console
$ wand t report.wand
Error: type error: 1:11: unbound variable 'alpha' -- 'wand d' lists the modules, 'wand d List' one module's members
Error: type error: 3:11: unbound variable 'beta' -- 'wand d' lists the modules, 'wand d List' one module's members
Error: type error: 5:11: unbound variable 'gamma' -- 'wand d' lists the modules, 'wand d List' one module's members
```

A fresh variable unifies with anything, so nothing below the miss reports a
consequence of it as a mistake of its own. Each name is reported once,
however many times it is written: the same name twice is one mistake.

A name that the same definition binds in another scope gets a different
message. It gives the line of that binding, and says that the binding does
not reach the use:

```ocaml
let f x =
  let g = (let y = 1 in y)
  y
-- type error: unbound variable 'y' -- 'y' is bound at line 2, but that
--   binding is not in scope here
```

Every other error still stops where it stood. A type that did not fit leaves
the wrong type behind, and carrying on from one invents mistakes the file
does not have. Where a file has both, the names are the answer — an error
raised after the first miss may be a consequence of it, and reporting a
consequence sends the reader to the wrong line.

`--json` gives one object per name. The position is the enclosing expression
for a name inside an application, which is where wand reports the first
error too, so two names in one call can share a position; the name in the
message is what tells them apart.

### Checking a tree

`wand t` takes a directory, or more than one path. A directory is searched all
the way down for `.wand` files, past `_build`, `_opam`, `.git` and
`node_modules`, and without following a link to a directory. A file named
directly is checked whatever it is called.

```console
$ wand t .
scripts/deploy.wand: type error: 3:11: unbound variable 'targt'
scripts/report.wand: warning: 5:1: V-BANG2: 'safe!' cannot raise, so the `!`
  promises a risk that is not there; it is 'safe'
12 files, 1 error, 1 warning
```

Every finding carries its path. One file's error does not stop the rest,
because a gate wants the whole list rather than the first line of it. The last
line counts what was covered, and it is printed even when nothing was found,
since silence reads the same as finding no files to check. The exit code is 1
if any file has an error, or if `--strict` is given and any file has a
violation.

`--json` gives one array for the whole run, each object carrying its `file`.
`--fix` writes every file it can fix and reports each correction under its
path.

One file named on its own is unchanged: it reports what the file checks out
as, with no path and no count.

```console
$ wand t script.wand
Int
```

### `--effects`

`wand t --effects` reports what a file reaches outside itself, and nothing
else. It names the file, then the set, in the notation a signature uses for
one:

```console
$ wand t --effects examples/ports/disk-threshold.wand
examples/ports/disk-threshold.wand ! {IO, Shell(df)}
```

Over a tree the `!` lines up, the column set by the longest path:

```console
$ wand t --effects examples
examples/hello.wand                 ! {}
examples/log-summary.wand           ! {IO}
examples/party.wand                 ! {Shell(whoami)}
examples/ports/disk-threshold.wand  ! {IO, Shell(df)}
examples/ports/http-retry.wand      ! {Clock, Env, IO, Net, Proc}
examples/sysinfo.wand               ! {Env, Shell(hostname, uname)}
32 files
```

A file that reaches nothing reports `! {}` rather than a blank, so a check
can match it. The exit code is 1 if any file fails to typecheck, because a
file that does not check has no inferred set; the rest of the tree still
reports.

The set is the one wand inferred, never the `uses` line. A file with no
manifest is unbounded rather than sealed, so reading the manifest would
report the emptiest set for the least bounded file in a tree. It names the
labels a manifest would name, so `Raise` is not among them: a raise does not
reach outside the file, which is why `uses {Raise}` draws `A-USES1`.

`Shell` is narrowed to the binaries the file runs, on the same rule the
manifest suggestion follows — only where every command word in the file is
literal, since an interpolated word may spawn anything. `Net` is never
narrowed here. A host list is something a manifest declares and wand checks
at the request; it is not inferred, so the label comes back bare.

`--json` gives an array of `{file, effects}`, one entry per file checked,
with the narrowing split out so a tool never parses `Shell(df)`:

```console
$ wand t --effects --json examples/ports/disk-threshold.wand
[{"file":"examples/ports/disk-threshold.wand",
  "effects":[{"label":"IO"},{"label":"Shell","allows":["df"]}]}]
```

`allows` is absent for a bare label. `--effects` answers one question, so it
does not also report lints, and it refuses `--fix` and `--expr`: a manifest
bounds a file, and an expression is not one.

### `--fix`

`wand t --fix script.wand` applies each correction that a machine can
apply. It writes the file, checks it again, and repeats until nothing more
applies. One fix can reveal another. A new binary in `Shell(...)` can reveal a
binary that no command runs. The fixes are the `fix` payloads that `--json`
reports: it creates a manifest, replaces one (which includes the line that the
manifest type error suggests), deletes a dead import, and inserts a missing
one. `IO.println` in a file without `import IO` names the module. The missing
line is therefore a correction, not a hint. An error that names one certain
change carries it too. `List.iter` becomes `List.each`, `List.contains`
becomes `List.contains?`, `Err` becomes `Error`, a parameter read only
through a field gets the type that has the field, and lines read as one
expression get the brackets and the `;` that the message shows. A value of
type `T` where a `String` is expected gets `T.to_string` around it, when
the module `T` has `to_string`: `expected String, got Path; Path.to_string
gives its text`. `String.of_int` becomes `Int.to_string`. A bare
constructor of a standard library module, such as `Sha256`, becomes
`Hash.Sha256` when only one module has that constructor, and the import
is the next fix. An error
whose change is a choice, such as a guess by spelling or two types that have
the field, keeps only its text. A fix applies only where the text at its
extent is the text it replaces, and only when the file still parses after
it. An inserted import goes under the
manifest. It joins the run of plain imports, in the order that run is kept,
above any destructured `let {a} = import X`. wand prints one line
for each applied fix: `rule: line — what changed`. With `--json` it prints the
applied set in the diagnostics shape. A parse error refuses the whole run, and
so does a type error with no fix. wand writes nothing, because a fix around a
broken file is a guess. Missing standard library imports are the one
exception. A `Hash.hex` in a file that has no `import Hash`, and no name
`Hash` of its own, is known from the source alone. So `wand t` reports
each missing import with the first error, and `--fix` adds them all first,
in one run, and keeps them when it then refuses at an error with no fix.
A plain `wand t` reports the findings that carry no fix,
and `--fix` leaves them alone.

### `--json`

With `--json`, `wand t` prints one JSON array on stdout, and nothing else.
The array holds one object for each diagnostic. The exit codes do not change.
Without the flag, the output for a person does not change.

Each finding and each error carries `severity`, either `"error"` or
`"warning"`. It carries `code`, such as `V-USES2` or `V-DROP1`. An error gets
`E-TYPE`, `E-PARSE`, `E-LEX` or `E-IMPORT`. It also carries `line`, `col` and
`message`.
`file` appears when a file was checked. A diagnostic that covers a
range also carries `end_line` and `end_col`, which are exclusive. A finding
spans the whole item. A type error spans the whole expression at fault. A lex
error spans the token that failed. Under `--strict`, a must-fix finding reports
as `"error"`. A correction that a machine can apply travels with it, in a `fix`
object. A manifest suggestion carries the exact line:

```json
{"severity":"warning","code":"V-USES2","line":1,"col":1,
 "message":"this file performs FS.Write and does not say so; it could declare \"uses {FS.Write}\"",
 "fix":{"insert_line":"uses {FS.Write}"}}
```

`A-USES1` and the manifest type error carry `fix.replace_line` instead.
`V-IMP2` carries `"fix":{"delete_line":true}`. A drift error whose correction
is one substitution carries `"fix":{"replace":{"from":"and","to":"&&"}}`. A
fix whose change is at an extent of its own carries that extent:
`"fix":{"replace_at":{"line":2,"col":13,"end_line":2,"end_col":14,"from":"r","to":"(r: ShellResult)"}}`.
The extent can be away from the diagnostic's own, as an annotation on a
parameter is away from the field access that needs it. A
typed hole has a shape of its own:

```json
{"kind":"hole","type":"Int -> Int -> Int ! 'e"}
```

The query commands also take `--json`. Each one prints one JSON value on
stdout, in place of its text. `wand d --json <name>` prints one object with
`name`, `type` and `doc`. A fact that the session does not have is `null`. wand
does not leave the key out:

```json
{"name":"List.map",
 "type":"('a -> 'b ! 'e) -> List 'a -> List 'b ! 'e",
 "doc":"Apply a function to every element of a list, returning a new list."}
```

`wand d --json` prints an array over the scope. A binding is
`{"name":...,"type":...}`. A module is `{"name":...,"module":true}`.
`wand d --json <module>` prints the members of the module, with qualified
names:

```json
[{"name":"List.all?","type":"('a -> Bool ! 'e) -> List 'a -> Bool ! 'e"},
 {"name":"List.any?","type":"('a -> Bool ! 'e) -> List 'a -> Bool ! 'e"}]
```

`wand s --json` prints one object for the whole run, after the run ends. A
correct JSON value cannot stream test by test. While the tests run, what they
print goes to stderr, so stdout holds the JSON only. A pass carries its
`label`. A fail carries `message`, which starts with the label, because the
`Test` module writes it that way. A test that raised, instead of failing an
assertion, has the status `"error"`. Both count in `failed`, and the exit code
does not change. A file that would not load, from a parse error or a missing
import, appears under `errors` and not under `tests`:

```json
{"tests":[{"file":"test_deploy.wand","status":"pass","label":"it adds"},
          {"file":"test_deploy.wand","status":"fail",
           "message":"it rounds: expected 4, got 3"}],
 "errors":[{"file":"test_broken.wand",
            "message":"parse error: 2:1: unexpected token: EOF"}],
 "passed":1,"failed":1}
```

### Formatter

`wand f <file>...` formats one or more `.wand` files in place. It
overwrites each file with the formatted text, and prints one line for each
file. A shell glob works: `wand f stdlib/*.wand` formats every file in
`stdlib/`.

The file is written beside and renamed into place, the way `FS.write_atomic`
writes: a reader never sees it half-written, it keeps the mode it had, and a
symlink is written through rather than replaced. `wand t --fix` writes the
same way.

wand keeps each comment and never drops one. It writes a
function of several equations back as separate clauses, as in
`let f 0 = ...` and `let f n = ...`. It does not leave the `match` that those
equations become.

wand writes the manifest in one canonical form. The labels come in display
order, which is alphabetical: `Env, FS.Read, FS.Write, IO, Proc, Raise, Shell`.
Every rendered effect set and every suggested manifest uses that order. The
binaries inside `Shell(...)` are sorted. If the form passes the column budget,
it wraps to one label per line. A long `Shell(...)` list wraps to one binary per
line in the same way.

In the first run of imports at the top of a file, the plain `import M`
statements come first, in alphabetical order. The let-imports follow, such as
`let {test} = import Test`, in source order. A let-import is an ordinary
binding, so wand never changes the order of two of them. wand leaves a region
with a comment in it exactly as written. An import after the first run stays
where it is.

wand wraps a line to 92 columns. That width fits the pane where people read
code, not the pane where they write it. A split diff gives each side about
ninety columns. A longer line scrolls sideways at the place where people look
hardest. The same width fits wand beside bash in a README or in a terminal
recording.

wand writes an item with a comment inside it exactly as you wrote it. To
format it, wand would decide which expression the comment belongs to now. A
comment moved to the wrong expression is worse than a comment left where its
author put it. Everything else has a formatting rule.

### Language server

`wand l` (or `wand lsp`) starts the language server. It speaks LSP over stdio. It is a
subcommand of the compiler binary, so the editor gets the same inference, the
same lint rules and the same formatter. The two cannot disagree. An editor that connects to it gets seven things. It gets a diagnostic on each
change. It gets hover, which shows the signature with its effect set, and the
doc string. It gets a lens above each definition carrying its inferred type,
which is hover's answer for a whole file at once. It gets completion. It gets
a quick fix that carries the correction that `wand t --fix` applies. It gets
formatting of the whole document. It gets go to definition, and a jump into
the standard library opens the source of the module from the binary, as a
read-only document.

Completion offers constructors after a dot: `Color.` lists the constructors
of `Color`, `apps.PullPolicy.` the constructors of a type in an imported
module, and `apps.` those constructors of the module that no other type in it
shares. Editors show them as constructors, apart from functions and values.

Hover reads the position as well as the word. A label inside `uses {...}` is
an effect and is described as one: `Env` names a module elsewhere in the same
file, and on the manifest line what it declares is the effect that module's
calls perform.

A qualified name resolves as you type it. Write `FS.write_file!` in a buffer
that has not imported `FS`, and the editor inserts `import FS` into the sorted
import block. It also adds `FS.Write` to the manifest. The edit fires only when
the member resolves. A miss gives a diagnostic, never a guess. The edit never
touches `Shell`. To add a binary, to widen the label or to narrow it is always
a quick fix that you can see. The editor extends a manifest. It never creates
one that you did not ask for.

The VS Code extension is at `editors/vscode/` in the wand repository. It has
syntax highlighting, which shows a domain literal as a constant and the shell
inside `$()`. It has the client for `wand lsp`. It has a "Rehearse (dry run)"
code lens on the manifest line, which runs `wand --dry-run` on the file. The
extension is not on the Marketplace yet. Its README says how to build it and
how to sideload it.

---

## Building

```bash
# Install dependencies (including test deps like alcotest)
opam install . --deps-only --with-test

# Build
dune build

# Run tests
dune test

# Create a local wand symlink for development
ln -sf _build/install/default/bin/wand wand
```

This needs OCaml 5.x and opam. `wand.opam` names the dependencies.
