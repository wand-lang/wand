open Wand
open Ast

let parse s =
  Lexer.tokenize s |> Parser.parse_expr

let expr = Alcotest.(testable Ast.pp Ast.equal)

let e label input expected =
  Alcotest.(check expr) label expected (parse input)

let parse_program s =
  Lexer.tokenize s |> Parser.parse_program

let refuses label src needle =
  match (try Ok (parse_program src) with Parser.ParseError (_, m) -> Error m) with
  | Ok _ -> Alcotest.failf "%s: expected a parse error" label
  | Error m ->
    if not (Lint.contains m needle) then
      Alcotest.failf "%s: expected %S in: %s" label needle m

(* ── A binding in a block ────────────────────────────────────────────────── *)

(* Inside parentheses a `let` binds for the rest of the block. `;` is what
   ends its right-hand side, exactly as a newline does at the top level of a
   file, so a block and a file read the same way.

   Before this, `(let x = 1; x + 2)` parsed -- and bound nothing. The
   binding took `Unit` for a body and died where it stood, and the error
   named the use site, which is not the mistake. *)

let runs label src expected =
  match Runner.run_string src with
  | Ok v -> Alcotest.(check string) label expected v
  | Error m -> Alcotest.failf "%s: %s" label m

let test_a_binding_in_a_block () =
  runs "one binding" "(let x = 1; x + 2)" "3";
  runs "two, in one block" "(let x = 1; let y = 2; x + y)" "3";
  runs "each sees the one before" "(let x = 1; let y = x + 1; y * 3)" "6";
  runs "statements after it"
    {|uses {IO}
import IO
(let x = 1; IO.println "a"; x + 1)|} "2";
  runs "a binding after a statement"
    {|uses {IO}
import IO
(IO.println "a"; let x = 1; x)|} "1";
  (* Every binding form reaches the same place in the parser. *)
  runs "annotated" "(let x : Int = 1; x + 1)" "2";
  runs "a function" "(let helper y = y + 1; helper 4)" "5";
  runs "an and group"
    "(let even n = if n == 0 then true else odd (n - 1) \
     and odd n = if n == 0 then false else even (n - 1); even 8)" "true"

(* `in` gives the name to the rest of the block, past a `;`, as in OCaml
   (#203). Brackets narrow. *)
let test_the_in_form_is_unchanged () =
  runs "in scopes past a ;" "(let x = 1 in x + 1; 9)" "9";
  runs "and the name reaches the statement after it" "(let x = 1 in x + 1; x + 2)" "3";
  (match Runner.run_string "((let x = 1 in x + 1); x + 2)" with
   | Ok v -> Alcotest.failf "expected x to be unbound, got %s" v
   | Error m ->
     if not (Lint.contains m "unbound variable 'x'") then
       Alcotest.failf "expected an unbound x, got: %s" m);
  runs "and it still works alone" "(let x = 1 in x + 1)" "2"

(* The one program whose meaning changes: a binding that bound nothing now
   binds. Pinned so the change is recorded rather than discovered. *)
let test_a_dead_binding_becomes_live () =
  runs "the inner binding wins" "let x = 0 in (let x = 1; x)" "1"

(* A block cannot end with a binding: nothing would read the name. It was
   silent before -- the binding took Unit for a body. *)
let test_a_block_cannot_end_with_a_binding () =
  refuses "on its own" "(let x = 1)" "this binding has no body";
  refuses "after a statement" {|(IO.println "a"; let x = 1)|} "this binding has no body";
  refuses "with a trailing semicolon" "(let x = 1;)" "this binding has no body"

(* ── A type on a pattern ─────────────────────────────────────────────────── *)

(* `(p: Pod)` gives a parameter a type, which is what lets a function read a
   field off one. The slot was refused before, with a message for the cons
   mistake -- and cons in a pattern is `[h :: t]`, in brackets, so the
   parenthesised form was never a pattern at all. One token tells them
   apart: a type starts with `Upper`, `'a` or `(`.

   Every parameter position funnels through the same two functions, so all
   of them gain it together. *)

(* `Ast.show_pat` prints the pattern under an annotation and not the
   annotation itself, so these compare a rendering that shows it. *)
let rec type_text (te : Ast.type_expr) =
  match te with
  | Ast.TEName n      -> n
  | Ast.TEQual (m, n) -> m ^ "." ^ n
  | Ast.TEVar (v, None)   -> "'" ^ v
  | Ast.TEVar (v, Some c) -> "'" ^ v ^ ": " ^ c
  | Ast.TEApp (f, a)  -> type_text f ^ " " ^ type_text a
  | Ast.TETuple ts    -> "(" ^ String.concat ", " (List.map type_text ts) ^ ")"
  | Ast.TEFun (a, b, _) -> type_text a ^ " -> " ^ type_text b

let rec pat_text (p : Ast.pat) =
  match p with
  | Ast.PAnnot (inner, te) -> "(" ^ pat_text inner ^ ": " ^ type_text te ^ ")"
  | other -> Ast.show_pat other

let params_text src =
  let prog = parse_program src in
  match prog.items with
  | Ast.TLLet (_, params, _) :: _ ->
    String.concat " " (List.map pat_text params)
  | _ -> Alcotest.failf "expected a let with parameters from: %s" src

let expr_pats src =
  match parse src with
  | Fn (ps, _) -> String.concat " " (List.map pat_text ps)
  | Let (_, Fn (ps, _), _, _) -> String.concat " " (List.map pat_text ps)
  | Match (_, (p, _, _) :: _) -> pat_text (Ast.strip_pat p)
  | With (_, p, _) -> pat_text p
  | e -> Alcotest.failf "no pattern in: %s" (Ast.show e)

let test_pattern_annotation () =
  let check = Alcotest.(check string) in
  check "a top-level let"   "(p: Pod)"           (params_text "let describe (p: Pod) = p.name");
  check "two of them"       "(a: Pod) (b: Pod)"  (params_text "let f (a: Pod) (b: Pod) = a");
  check "a local let"       "(p: Pod)"
    (expr_pats "let inner (p: Pod) = p.name in inner");
  check "a lambda"          "(p: Pod)"           (expr_pats "fn (p: Pod) -> p");
  check "an arm of a match" "(p: Pod)"           (expr_pats "match x with | (p: Pod) -> p");
  check "a resource bracket" "(d: Path)"         (expr_pats "with r as (d: Path) -> d");
  (* A type of any shape, not only a name. *)
  check "an applied type"   "(xs: List Pod)"     (expr_pats "fn (xs: List Pod) -> xs");
  check "a tuple type"      "((a, b): (Pod, Pod))"
    (expr_pats "fn ((a, b): (Pod, Pod)) -> a");
  check "an arrow type"     "(f: Pod -> String)"
    (expr_pats "fn (f: Pod -> String) -> f");
  (* The spacing is the author's; the parser reads both. *)
  check "a space before the colon" "(p: Pod)"    (expr_pats "fn (p : Pod) -> p")

(* The message this slot used to hold still meets the mistake it was written
   for. This is the regression that matters: the change edits the code path
   that produces it. *)
let test_the_cons_mistake_still_reports () =
  refuses "in a match arm" "match xs with | (x : xs) -> x"
    "a cons pattern is written in square brackets";
  refuses "in a parameter" "let f (x : xs) = x"
    "a cons pattern is written in square brackets";
  (* And the real cons pattern is untouched. *)
  Alcotest.(check string) "cons in brackets" "[h :: t]"
    (expr_pats "match xs with | [h :: t] -> h")

(* `[a, b :: t]` is `[a :: b :: t]`: the elements before the `::` are its
   heads in order (#117). *)
let test_commas_before_cons () =
  let check = Alcotest.(check string) in
  check "two heads" "[a :: [b :: t]]"
    (expr_pats "match xs with | [a, b :: t] -> a");
  check "three heads" "[a :: [b :: [c :: t]]]"
    (expr_pats "match xs with | [a, b, c :: t] -> a");
  check "the same as the chain" "[a :: [b :: t]]"
    (expr_pats "match xs with | [a :: b :: t] -> a");
  check "a chained tail" "[a :: [b :: [c :: t]]]"
    (expr_pats "match xs with | [a, b :: c :: t] -> a");
  check "a plain list is still a list" "[a, b]"
    (expr_pats "match xs with | [a, b] -> a")

(* A `:` written for cons carries the fix to `::` when no type can follow
   it, and none when one can (#117). *)
let test_cons_colon_fix () =
  let fix_of src =
    match Parser.parse_program (Lexer.tokenize src) with
    | _ -> Alcotest.failf "expected a parse error for: %s" src
    | exception (Parser.ParseError _ as e) -> (Runner.diag_of_exn e).Diag.fix
  in
  let colon_at line col = function
    | Some (Diag.ReplaceAt { at; from_ = ":"; to_ = "::" }) ->
      at.Token.line = line && at.Token.col = col
    | _ -> false
  in
  let check = Alcotest.(check bool) in
  check "in brackets" true
    (colon_at 1 20 (fix_of "match xs with | [h : t] -> h"));
  check "in brackets, the first of a chain" true
    (colon_at 1 20 (fix_of "match xs with | [a : b : t] -> a"));
  check "after commas" true
    (colon_at 1 23 (fix_of "match xs with | [a, b : t] -> a"));
  check "in parentheses" true
    (colon_at 1 20 (fix_of "match xs with | (x : xs) -> x"));
  check "in a constructor's payload" true
    (colon_at 1 23 (fix_of "match xs with | Ok (x : xs) -> x"));
  check "a type may follow" true
    (fix_of "match xs with | [x : Int] -> x" = None)

(* ── Brace maps ──────────────────────────────────────────────────────────── *)

let test_brace_map_literal () =
  e "brace map" "{x = 1, y = 2}" (MapLit [("x", Int 1); ("y", Int 2)]);
  e "empty map" "{}" (MapLit []);
  e "quoted key" {|{"two words" = 1}|} (MapLit [("two words", Int 1)]);
  e "nested in interpolation" {|"%{f {x = 1}}"|}
    (Interp ([("", App (Var "f", MapLit [("x", Int 1)]))], ""))

let test_brace_map_pattern () =
  e "rename" "match m with | {x = a} -> a"
    (Match (Var "m", [(PMap [("x", PVar "a")], None, Var "a")]));
  e "pun" "match m with | {x, y} -> x"
    (Match (Var "m", [(PMap [("x", PVar "x"); ("y", PVar "y")], None, Var "x")]));
  e "pun and rename mixed" "match m with | {x, y = b} -> b"
    (Match (Var "m", [(PMap [("x", PVar "x"); ("y", PVar "b")], None, Var "b")]));
  e "empty map pattern" "match m with | {} -> 0"
    (Match (Var "m", [(PMap [], None, Int 0)]));
  (match (try Ok (parse {|match m with | {"two words"} -> 0|})
          with Parser.ParseError _ as e -> Error e) with
   | Error _ -> ()
   | Ok _ -> Alcotest.fail "a quoted key must not pun")

let test_brace_import_destructure () =
  let prog = parse_program "let {test} = import Test\n1" in
  match prog.items with
  | [TLLetPat (PMap [("test", PVar "test")], _); TLExpr _] -> ()
  | _ -> Alcotest.fail "expected a TLLetPat with a punned PMap"

(* A literal binder makes a top-level item, as `_` does, with or without
   brackets. Without them it used to be a `let` taking the rest of the file
   as its body, and `wand f`, which drops the brackets, moved a file from
   the one to the other. Found by test/fuzz (#83). *)
let test_a_literal_binder_is_a_top_level_item () =
  List.iter (fun src ->
    match (parse_program src).items with
    | [TLLetPat _; TLLet ("x", [], _)] -> ()
    | _ -> Alcotest.failf "expected two items from %S" src)
    ["let 0 = 0\nlet x = 1\n"; "let (0) = 0\nlet x = 1\n";
     "let \"a\" = \"a\"\nlet x = 1\n"; "let true = true\nlet x = 1\n"]

(* An import statement is the keyword and the name, and the line ends there.
   What followed on the same line used to become a second top-level item:
   `import S(import S)` parsed as two imports where one application was
   written, and the formatter then sorted the pair and moved the file on
   every pass. Found by test/fuzz. *)
(* `in` is a `let`'s own keyword and means nothing without one. Reached with
   no binding open, the message used to name the bracket or the token and
   leave the reader to work out which of the three parts was wrong. *)
let test_a_stray_in_names_the_binding_it_wants () =
  refuses "inside brackets" "let f = (fn () -> g x in y)\nf\n"
    "'in' closes a 'let' and there is none open here";
  refuses "at the top level" "let g x = x\ng 1 in 2\n"
    "'in' closes a 'let' and there is none open here";
  (* The binding it asks for is the fix, and it parses. *)
  (match parse_program "let f = (fn () -> let _ = g x in y)\nf\n" with
   | _ -> ()
   | exception Parser.ParseError (_, m) ->
     Alcotest.failf "the corrected form should parse: %s" m)

let test_an_import_statement_ends_at_its_name () =
  refuses "applied on the same line" "import S(import S)\n"
    "an import statement ends with the module name";
  (* The message names the way to the module, which differs by import: a
     stdlib module binds its own name, a path has to be bound. *)
  refuses "a stdlib module says what it binds" "import S(1)\n"
    "it binds 'S', so 'S.member' reaches into it";
  refuses "a path says to bind it" "import ./p(1)\n"
    "write 'let Name = import ./p' to bind it";
  refuses "an operator on the same line" "import N-1\n"
    "an import statement ends with the module name";
  (* A trailing comment is not something on the line. *)
  (match (parse_program "import IO -- why\n1\n").items with
   | [TLImport (StdlibModule "IO"); TLExpr _] -> ()
   | _ -> Alcotest.fail "a comment after an import ends the statement")

(* ── Literals ────────────────────────────────────────────────────────────── *)

let test_lits () =
  e "int"    "42"         (Int 42);
  e "float"  "3.14"       (Float 3.14);
  e "string" {|"hello"|}  (String "hello");
  e "true"   "true"       (Bool true);
  e "false"  "false"      (Bool false);
  e "unit"   "()"         Unit

let test_domain_lits () =
  e "path"     "/etc/foo"             (Path "/etc/foo");
  e "date"     "2024-01-15"           (DateTime "2024-01-15");
  e "duration" "5min"                 (Duration "5min");
  e "url"      "https://example.com"  (URL ("https://example.com", None));
  e "ipv4"     "192.168.1.1"          (IPv4 "192.168.1.1");
  e "size"     "10MB"                 (Size "10MB")

(* ── Variables & constructors ────────────────────────────────────────────── *)

let test_vars () =
  e "ident"  "foo"   (Var "foo");
  e "upper"  "Some"  (Constr "Some");
  e "hole"   "?"     Hole

(* ── Unary operators ─────────────────────────────────────────────────────── *)

let test_unary () =
  e "neg"  "-42"    (UnOp ("-", Int 42));
  e "not"  "!true"  (UnOp ("!", Bool true))

(* ── Binary operators & precedence ──────────────────────────────────────── *)

let test_binop () =
  e "add"  "1 + 2"  (BinOp ("+", Int 1, Int 2));
  e "sub"  "1 - 2"  (BinOp ("-", Int 1, Int 2));
  e "mul"  "2 * 3"  (BinOp ("*", Int 2, Int 3));
  e "div"  "6 / 2"  (BinOp ("/", Int 6, Int 2))

let test_precedence () =
  e "mul before add"
    "1 + 2 * 3"
    (BinOp ("+", Int 1, BinOp ("*", Int 2, Int 3)));
  e "left assoc"
    "1 * 2 + 3"
    (BinOp ("+", BinOp ("*", Int 1, Int 2), Int 3));
  e "cmp lower than arith"
    "x + 1 == y"
    (BinOp ("==", BinOp ("+", Var "x", Int 1), Var "y"))

let test_pipeline () =
  e "pipeline"
    "xs |> map f"
    (BinOp ("|>", Var "xs", App (Var "map", Var "f")))

let test_logical () =
  e "and"  "a && b"  (BinOp ("&&", Var "a", Var "b"));
  e "or"   "a || b"  (BinOp ("||", Var "a", Var "b"))

(* ── Parentheses ─────────────────────────────────────────────────────────── *)

let test_parens () =
  e "override prec"
    "(1 + 2) * 3"
    (BinOp ("*", BinOp ("+", Int 1, Int 2), Int 3))

(* ── Function application ────────────────────────────────────────────────── *)

let test_app () =
  e "one arg"   "f x"    (App (Var "f", Var "x"));
  e "two args"  "f x y"  (App (App (Var "f", Var "x"), Var "y"));
  e "unit arg"  "f ()"   (App (Var "f", Unit));
  e "app then op"
    "f x + 1"
    (BinOp ("+", App (Var "f", Var "x"), Int 1));
  (* A newline inside an open paren doesn't end the argument list -- it's
     still one call, not a parse error and not two unrelated expressions. *)
  e "multi-line args inside parens"
    "f (1, 2,\n   3, 4)"
    (App (Var "f", Tuple [Int 1; Int 2; Int 3; Int 4]));
  e "newline before an argument's own open paren"
    "f (g x,\n   (h y))"
    (App (Var "f", Tuple [App (Var "g", Var "x"); App (Var "h", Var "y")]))

(* A newline inside an open paren must never cause a multi-line call to be
   silently read as two separate top-level statements (the original bug: a
   truncated application not nested in any pending close-bracket consumer
   just let a fresh top-level expression start on the next line, with no
   error at all). *)
let test_program_newlines () =
  let prog = parse_program "f (1, 2,\n   3, 4)" in
  Alcotest.(check int) "single top-level item" 1 (List.length prog.items);
  (match prog.items with
   | [TLExpr e] ->
     Alcotest.(check expr) "single App top-level item"
       (App (Var "f", Tuple [Int 1; Int 2; Int 3; Int 4])) e
   | _ -> Alcotest.fail "expected a single TLExpr top-level item")

(* The other half of the same rule: a newline ends a statement only at the
   top level, so anything that raises the bracket depth and does not put it
   back stops every later line from ending. `type X (T, U)` tries the named
   field list first and rewinds when there is no `:`, and the rewind used to
   leave the `(` counted -- after which `let n = 5` swallowed the definition
   below it, and `wand f` wrote the joined reading back to the file. *)
let test_rewind_keeps_bracket_depth () =
  let prog = parse_program "type Span (Int, Int)\nlet n = 5\nf n\n" in
  Alcotest.(check int) "three top-level items" 3 (List.length prog.items);
  match prog.items with
  | [_; TLLet (_, [], body); TLExpr _] ->
    Alcotest.(check expr) "the binding stops at its own line" (Int 5)
      (Ast.strip_located body)
  | _ -> Alcotest.fail "expected a type, a binding and an expression"

(* And the same rule for the payload a constructor takes in brackets. The
   uppercase payload already stopped at a line back at the declaration's own
   column; the bracketed one did not, so `type Colour = Red` followed by a
   line opening with `(` read that line as Red's field list. `wand f` writes
   a leading unary minus bracketed, which turned two items into source the
   parser then refused. Found by test/fuzz. *)
let test_a_bracketed_payload_stops_at_the_line_end () =
  let prog = parse_program "type Colour = Red\n(1, 2)\n" in
  Alcotest.(check int) "two top-level items" 2 (List.length prog.items);
  (match prog.items with
   | [_; TLExpr e] ->
     Alcotest.(check expr) "the bracket starts its own item"
       (Tuple [Int 1; Int 2]) (Ast.strip_located e)
   | _ -> Alcotest.fail "expected a type and an expression");
  (* Indented past the `type`, it is still the payload it looks like. *)
  let payload = parse_program "type Shape = Circle\n  (Int)\nlet f x = x\n" in
  Alcotest.(check int) "an indented bracket stays the payload" 2
    (List.length payload.items);
  (* The single-constructor shorthand reads the same way, so a field list
     back at column one is not one -- and says so where it is written. *)
  refuses "the shorthand's field list" "type Span\n(Int, Int)\n" "expected =";
  let shorthand = parse_program "type Span\n  (Int, Int)\nlet n = 5\n" in
  Alcotest.(check int) "an indented field list is still one" 2
    (List.length shorthand.items)

(* The bracket a constructor takes as its payload has to be one the statement
   is still open for. `peek` steps over a newline without asking, so a
   constructor alone on its line absorbed a bracket that opened the next item
   -- `H` and `("s" H)` were two items, and reading the formatter's own output
   back made them one, so `wand f` never settled. Found by test/fuzz. *)
let test_a_constructor_payload_stops_at_the_line_end () =
  let prog = parse_program "H\n(\"s\" H)\n" in
  Alcotest.(check int) "two top-level items" 2 (List.length prog.items);
  (* Indented past the item, it is the payload it looks like. *)
  let payload = parse_program "let a = S\n  (1)\nlet b = 2\n" in
  Alcotest.(check int) "an indented bracket stays the payload" 2
    (List.length payload.items);
  (* And a bracket the statement itself opened suspends the rule, so a
     newline inside one means nothing -- which is the general rule, not an
     exception made here. *)
  Alcotest.(check expr) "inside a bracket it is still the payload"
    (parse "(S (1))") (parse "(S\n(1))");
  (* On one line, nothing changes. *)
  Alcotest.(check expr) "on one line" (parse "S(1)") (parse "S (1)")

(* ── Tuples ──────────────────────────────────────────────────────────────── *)

let test_tuple () =
  e "pair"    "(1, 2)"     (Tuple [Int 1; Int 2]);
  e "triple"  "(1, 2, 3)"  (Tuple [Int 1; Int 2; Int 3])

(* ── Lists ───────────────────────────────────────────────────────────────── *)

let test_list () =
  e "empty"    "[]"           (List []);
  e "one"      "[1]"          (List [Int 1]);
  e "several"  "[1, 2, 3]"   (List [Int 1; Int 2; Int 3]);
  e "strings"  {|["a", "b"]|} (List [String "a"; String "b"])

(* ── Constructor application (named) ─────────────────────────────────────── *)

let test_constr_app () =
  e "named construction"
    {|Point(x = 1, y = 2)|}
    (ConstrApp ("Point", [Some "x", Int 1; Some "y", Int 2], None));
  e "single named field"
    "Circle(radius = 5)"
    (ConstrApp ("Circle", [Some "radius", Int 5], None))


(* ── Constructor application (positional) ────────────────────────────────── *)

(* Parentheses group a tuple; several arguments are juxtaposed. This used to
   depend on the constructor's declared arity, which the parser only knew for
   types declared in the file being parsed -- so `Some (1, 2)` parsed one way
   inside Option and another way everywhere else. These assert the parse
   itself, not merely that a program using it typechecks. *)

let test_constr_positional () =
  e "parenthesised arguments are one tuple"
    "Some (1, 2)"
    (App (Constr "Some", Tuple [Int 1; Int 2]));
  e "regardless of the constructor"
    "Whatever (1, 2)"
    (App (Constr "Whatever", Tuple [Int 1; Int 2]));
  e "several arguments are juxtaposed"
    "R 3 4"
    (App (App (Constr "R", Int 3), Int 4));
  e "a single parenthesised argument is just that argument"
    "Some (1)"
    (App (Constr "Some", Int 1));
  (* Empty parentheses are the bare form with a space before them or
     without one (#231): the unit where the constructor carries one value,
     a field list naming no fields where it has fields. *)
  e "the unit after a space"
    "Some ()"
    (ConstrBare ("Some", []));
  e "a bracket of names after a space"
    "Some (x)"
    (ConstrBare ("Some", ["x"]));
  e "no fields against the name"
    "Stats()"
    (ConstrBare ("Stats", []));
  (* As in a pattern, bare names are left for the declaration to read. *)
  e "bare identifiers stay undecided"
    "Point(x, y)"
    (ConstrBare ("Point", ["x"; "y"]));
  e "a pun after a named field"
    "Point(x = 1, y)"
    (ConstrApp ("Point", [(Some "x", Int 1); (Some "y", Var "y")], None));
  (* `T(r, b = 3)` was the update long before puns, and stays it. *)
  e "a name before a named field is the base of an update"
    "Point(x, y = 1)"
    (ConstrUpdate ("Point", Var "x", [("y", Int 1)], None))


(* Only a `,` makes a constructor's bracket a field list -- a construction
   names its fields one per comma, so a `;` in there can only be the
   ordinary block. It used to be a parse error, which `wand f` reached by
   writing an application head without its brackets: `(Some)(a; b)` parsed,
   and came back as `Some (a; b)`, which did not. Found by test/fuzz. *)

let test_constr_bracket_holds_a_block () =
  e "a block is the payload"
    "Some (1; 2)"
    (App (Constr "Some", Seq (Int 1, Int 2)));
  e "and reads the same as the head written out"
    "(Some)(1; 2)"
    (parse "Some (1; 2)");
  e "a trailing `;` is allowed, as in any block"
    "Some (1;)"
    (App (Constr "Some", Int 1));
  e "a binding opens one"
    "Some (let x = 1; x)"
    (parse "(Some)(let x = 1; x)");
  runs "and it evaluates" "match Some (1; 2) with | Some n -> n | None -> 0" "2";
  runs "a binding in it evaluates"
    "match Some (let x = 1; x + 1) with | Some n -> n | None -> 0" "2"

let test_constr_positional_patterns () =
  (* Bare names are the one list the parser leaves undecided, so the tuple
     under a constructor is written with something that is not one. *)
  e "a tuple pattern under a constructor"
    "match v with\n| Some (a, [b]) -> a"
    (Match (Var "v", [
      (PConstr ("Some", [PTuple [PVar "a"; PList [PVar "b"]]]), None, Var "a");
    ]));
  e "juxtaposed sub-patterns"
    "match v with\n| R a b -> a"
    (Match (Var "v", [
      (PConstr ("R", [PVar "a"; PVar "b"]), None, Var "a");
    ]))

(* ── Or-patterns (#141) ─────────────────────────────────────────────────── *)

(* An arm runs to its `->`, so a `|` before the arrow gives the arm one more
   pattern, on its line or on the next. *)
let test_or_patterns () =
  e "two alternatives on one line"
    "match v with\n| Some 1 | Some 2 -> a\n| _ -> b"
    (Match (Var "v", [
      (POr [PConstr ("Some", [Int 1]); PConstr ("Some", [Int 2])], None, Var "a");
      (Wild, None, Var "b");
    ]));
  e "an alternative on the next line, with its own `|`"
    "match v with\n| 1\n| 2 -> a\n| _ -> b"
    (Match (Var "v", [
      (POr [Int 1; Int 2], None, Var "a");
      (Wild, None, Var "b");
    ]));
  e "a guard follows the last alternative and covers them all"
    "match v with\n| Ok x | Error x if x > 0 -> x\n| _ -> 0"
    (Match (Var "v", [
      (POr [PConstr ("Ok", [PVar "x"]); PConstr ("Error", [PVar "x"])],
       Some (BinOp (">", Var "x", Int 0)), Var "x");
      (Wild, None, Int 0);
    ]));
  e "inside brackets, in a pattern"
    "match v with\n| Some (1 | 2) -> a\n| _ -> b"
    (Match (Var "v", [
      (PConstr ("Some", [POr [Int 1; Int 2]]), None, Var "a");
      (Wild, None, Var "b");
    ]));
  e "inside a tuple"
    "match v with\n| (1 | 2, x) -> x\n| _ -> b"
    (Match (Var "v", [
      (PTuple [POr [Int 1; Int 2]; PVar "x"], None, Var "x");
      (Wild, None, Var "b");
    ]));
  (* The column rule still ends a nested match: the outer arm below holds
     two alternatives of its own. *)
  e "a nested match keeps its arms"
    "match v with\n| [n] ->\n  match n with\n  | 1 | 2 -> a\n  | _ -> b\n| [] | [_, _] -> c\n| _ -> d"
    (Match (Var "v", [
      (PList [PVar "n"], None,
       Match (Var "n", [
         (POr [Int 1; Int 2], None, Var "a");
         (Wild, None, Var "b");
       ]));
      (POr [PList []; PList [Wild; Wild]], None, Var "c");
      (Wild, None, Var "d");
    ]));
  runs "the first alternative that matches binds"
    "match [1, 2, 3] with | [a, b] | [b, a, _] -> a - b | _ -> 0" "1";
  runs "an alternative inside a pattern"
    "match Some 3 with | Some (1 | 3) -> \"yes\" | _ -> \"no\"" "yes";
  runs "a guard over every alternative"
    "match Error 5 with | Ok x | Error x if x > 9 -> x | _ -> 0" "0"

(* ── Handler cases ────────────────────────────────────────────────────────── *)

(* An operation is the call it stands for with a `!` where its dot goes. The
   lexer hands back `FS!` as one Upper token and `read_file` as an
   identifier, so the case parser has to join them. *)

let test_handler_arm_operations () =
  e "a family-qualified operation"
    "handle body with\n| FS!read_file p k -> p"
    (Handle (Var "body", [
      Ast.EffectCase ([("FS!read_file", PVar "p")], "k", Var "p");
    ]));
  e "several cases, including a return"
    "handle body with\n| Shell!run c k -> c\n| return r -> r"
    (Handle (Var "body", [
      Ast.EffectCase ([("Shell!run", PVar "c")], "k", Var "c");
      Ast.ReturnCase (PVar "r", Var "r");
    ]))
  ;
  e "several operations share one arm"
    "handle body with\n| FS!append p k | FS!write_file p k -> k ()"
    (Handle (Var "body", [
      Ast.EffectCase ([("FS!append", PVar "p"); ("FS!write_file", PVar "p")], "k",
        App (Var "k", Unit));
    ]));
  e "one operation on each line"
    "handle body with\n| FS!append p k\n| FS!write_file p k -> k ()\n| return r -> r"
    (Handle (Var "body", [
      Ast.EffectCase ([("FS!append", PVar "p"); ("FS!write_file", PVar "p")], "k",
        App (Var "k", Unit));
      Ast.ReturnCase (PVar "r", Var "r");
    ]));
  refuses "the operations of an arm name one continuation"
    "let f b = handle b () with\n| FS!append p k | FS!write_file p j -> k ()"
    "names its continuation 'j'";
  refuses "a return case has an arm of its own"
    "let f b = handle b () with\n| FS!append p k | return r -> r"
    "a `return` case cannot share an arm"


(* ── Field access ────────────────────────────────────────────────────────── *)

let test_field () =
  e "field"  "r.name"  (Field (Var "r", "name"));
  e "chain"  "r.a.b"   (Field (Field (Var "r", "a"), "b"));
  (* `.field` binds to the immediately preceding atom, not the whole
     application chain: `f x.y` is `f (x.y)`, not `(f x).y`. *)
  e "field on argument"
    "f x.y"
    (App (Var "f", Field (Var "x", "y")));
  e "chained field on argument"
    "f x.a.b"
    (App (Var "f", Field (Field (Var "x", "a"), "b")));
  (* `p.1` reads the element of a tuple at that position. The label keeps
     its digits, and `p.0.1` is two accesses (#144). *)
  e "tuple index"  "p.1"   (Field (Var "p", "1"));
  e "nested index" "p.0.1" (Field (Field (Var "p", "0"), "1"));
  e "index on argument" "f p.1" (App (Var "f", Field (Var "p", "1")));
  e "index after a field" "r.pair.0" (Field (Field (Var "r", "pair"), "0"));
  e "index on a tuple" "(a, b).1" (Field (Tuple [Var "a"; Var "b"], "1"))

(* ── Let ─────────────────────────────────────────────────────────────────── *)

let test_let () =
  (* `in` and a block's `;` bind the name over the same body, so they build
     one node. A `;` after the body does not stop the name: it reaches the
     rest of the block, as in OCaml (#203). Brackets narrow. *)
  e "simple"
    "let x = 1 in x"
    (Let (PVar "x", Int 1, Var "x", LetBlock));
  e "the name reaches past a ;"
    "(let x = 1 in x; 9)"
    (Let (PVar "x", Int 1, Seq (Var "x", Int 9), LetBlock));
  e "brackets narrow"
    "((let x = 1 in x); 9)"
    (Seq (Let (PVar "x", Int 1, Var "x", LetBlock), Int 9));
  e "wildcard"
    "let _ = f () in 0"
    (Let (Wild, App (Var "f", Unit), Int 0, LetBlock));
  e "tuple pattern"
    "let (a, b) = p in a"
    (Let (PTuple [PVar "a"; PVar "b"], Var "p", Var "a", LetBlock))

(* Local multi-equation continuation clauses accept either a bare repeated
   name or a repeated `let` (matching the top-level `let f 0 = .. / let
   f n = ..` syntax) -- both must parse to the identical merged AST. *)
let test_local_multi_equation () =
  let bare = parse "let f 0 = 1\nf n = n * f (n - 1)\nin f 5" in
  let with_let = parse "let f 0 = 1\nlet f n = n * f (n - 1)\nin f 5" in
  Alcotest.(check expr) "let-prefixed matches bare form" bare with_let;
  (match bare with
   | Let (PVar "f", Fn ([PVar "_p0"], Match (Var "_p0", [(Int 0, None, _); (PVar "n", None, _)])), _, _) -> ()
   | _ -> Alcotest.fail "expected a merged multi-equation Fn/Match")

(* Without its `let`, a line that repeats the name may be a call rather
   than a second equation. An argument that is no pattern says it is a call:
   `log (String.upper "a")` under `let log x = x` was a parse error, read as
   an equation whose pattern did not parse. Found by test/fuzz (#182). *)
let test_a_call_is_not_another_equation () =
  runs "a call below the definition"
    "import String\nlet main () =\n  let log x = x\n  log (String.upper \"a\")\nmain ()"
    "A";
  runs "an equation still continues it"
    "let main () =\n  let f 0 = 1\n  f n = n * f (n - 1)\n  f 5\nmain ()"
    "120"

(* A bracketed sequence is the same statements as a block, and takes the
   same steps: a position is a step `Wand.limit` counts, and the bracket
   carried one more than the block. `wand f` writes a block under an `fn`
   argument as a bracket, so formatting a file changed what `Wand.cost`
   answered. Found by test/fuzz (#181). *)
let test_a_bracket_takes_the_steps_a_block_takes () =
  let cost body =
    Printf.sprintf "import List\nimport Wand\nlet (_, n) = Wand.cost (fn () ->%s)\nn" body
  in
  let block = "\n  List.length [1]\n  List.length [2]" in
  let steps src =
    match Runner.run_string src with
    | Ok v -> v
    | Error m -> Alcotest.failf "%s" m
  in
  let want = steps (cost block) in
  runs "a bracket" (cost " (List.length [1]; List.length [2])") want;
  runs "a bracket below" (cost "\n  (List.length [1]; List.length [2])") want;
  runs "a bracket in a then branch"
    (cost " if true then (List.length [1]; List.length [2]) else 0")
    (steps (cost (" if true then" ^ "\n    List.length [1]\n    List.length [2]\n  else 0")))

(* `T(r, b = 3)` is `r` with `b` replaced. `T(a, b)` is still `T` applied to
   a pair: the `ident =` after the comma is what separates them, and the
   parser asks only once the first item is read. *)
let test_record_update () =
  e "one field"
    "T(r, b = 3)"
    (ConstrUpdate ("T", Var "r", [("b", Int 3)], None));
  e "several fields"
    "T(r, a = 1, b = 2)"
    (ConstrUpdate ("T", Var "r", [("a", Int 1); ("b", Int 2)], None));
  e "the base is any expression"
    "T(f x, b = 3)"
    (ConstrUpdate ("T", App (Var "f", Var "x"), [("b", Int 3)], None));
  (* Bare names are the one list the parser leaves undecided, so the pair
     payload is written with something that is not one. *)
  e "a pair payload is untouched"
    "T(a, [b])"
    (App (Constr "T", Tuple [Var "a"; List [Var "b"]]))

(* A field name is not a name any scope can see, so a word the language has
   taken reads as itself there. `type` is what the API a script decodes
   calls the field, whatever wand calls the keyword. *)
let test_keyword_field_names () =
  e "named field"
    "C(type = 1)"
    (ConstrApp ("C", [(Some "type", Int 1)], None));
  e "beside an ordinary one"
    "C(type = 1, n = 2)"
    (ConstrApp ("C", [(Some "type", Int 1); (Some "n", Int 2)], None));
  e "update"
    "C(r, type = 1)"
    (ConstrUpdate ("C", Var "r", [("type", Int 1)], None));
  e "read back off a value"
    "c.type"
    (Field (Var "c", "type"));
  e "and again through one"
    "c.spec.type"
    (Field (Field (Var "c", "spec"), "type"));
  e "another one"
    "C(when = 1)"
    (ConstrApp ("C", [(Some "when", Int 1)], None));
  ignore (parse_program "type C(type: String, when: Int)");
  ignore (parse_program "let f c = match c with | C(type = t) -> t");
  (* The short form is the one field position this cannot reach: it would
     have to bind the word as well as name the field. *)
  refuses "no short form in a construction"
    "type C(type: Int, n: Int)\nlet c = C(1, 2)\nlet d = C(type, n = 2)"
    "cannot take the short form";
  refuses "nor in a pattern"
    "type C(type: Int, n: Int)\nlet f c = match c with | C(type, n = 2) -> n"
    "cannot take the short form"

(* ── Interfaces ───────────────────────────────────────────────────────────── *)

(* An interface is declared the way a type is -- a name, its parameters, and
   a list of named things with their types -- because wand already has that
   shape and it means the same thing here. An implementation is a run of
   `let` bindings, where a `;` separates siblings rather than nesting one
   inside the next. *)
let test_interface_and_implement () =
  let items src = (parse_program src).items in
  (match items "interface Ord 'a(max: 'a -> 'a -> 'a, min: 'a -> 'a -> 'a)" with
   | [Ast.TLInterface (i, _)] ->
     Alcotest.(check string) "its name" "Ord" i.Ast.if_name;
     Alcotest.(check (list string)) "its parameters" ["a"] i.Ast.if_params;
     Alcotest.(check (list string)) "its members" ["max"; "min"]
       (List.map fst i.Ast.if_members)
   | _ -> Alcotest.fail "expected one interface");
  (* A member's type is ended by the comma or the closing parenthesis, so an
     arrow needs no parentheses of its own -- the same rule a named field
     follows. *)
  (match items "interface Eq 'a(same?: 'a -> 'a -> Bool)" with
   | [Ast.TLInterface (i, _)] ->
     Alcotest.(check int) "one member" 1 (List.length i.Ast.if_members)
   | _ -> Alcotest.fail "expected one interface");
  (match items "implement Ord Int =\n  let max a b = a;\n  let min a b = b" with
   | [Ast.TLImplement (im, _)] ->
     Alcotest.(check string) "the interface" "Ord" im.Ast.im_iface;
     Alcotest.(check int) "one type argument" 1 (List.length im.Ast.im_args);
     Alcotest.(check (list string)) "two siblings, not one nested in the next"
       ["max"; "min"] (List.map (fun (n, _, _, _) -> n) im.Ast.im_binds)
   | _ -> Alcotest.fail "expected one implementation");
  (* Reached through the module that declares it. *)
  (match items "implement ord.Ord Int =\n  let max a b = a" with
   | [Ast.TLImplement (im, _)] ->
     Alcotest.(check string) "qualified" "ord.Ord" im.Ast.im_iface
   | _ -> Alcotest.fail "expected one implementation");
  refuses "an implementation is let bindings"
    "implement Ord Int =\n  max a b = a"
    "run of 'let' bindings";
  refuses "an interface lists its members"
    "interface Ord 'a"
    "lists its members"

(* A run of comments above a member is its doc, exactly as it is above a
   top-level binding. Without this every member moved into a block would
   lose its documentation. *)
let test_a_member_carries_its_doc () =
  let prog = parse_program
    "interface Ord 'a(max: 'a -> 'a -> 'a)\n\n\
     implement Ord Int =\n\
     \  -- The larger of two.\n\
     \  let max a b = a" in
  match List.assoc_opt "max" prog.Ast.docs with
  | Some d -> Alcotest.(check string) "the member's doc" "The larger of two." d
  | None -> Alcotest.fail "the member lost its doc"

(* A named field is ended by the comma or the closing parenthesis, so its
   type may be a function with no parentheses of its own. A positional field
   is ended by nothing, which is why `type P = P List Int` stays two
   fields. *)
let test_named_field_arrow () =
  let fields src =
    match (parse_program src).items with
    | [Ast.TLType (Ast.Variants (_, _, [c]), _)] -> c.Ast.fields
    | _ -> Alcotest.failf "expected one constructor in: %s" src
  in
  Alcotest.(check int) "an arrow is one field"
    1 (List.length (fields "type T(f: Int -> Int)"));
  Alcotest.(check int) "a curried arrow is still one"
    1 (List.length (fields "type T(f: Int -> Int -> Int)"));
  Alcotest.(check int) "two of them are two"
    2 (List.length (fields "type T(f: Int -> Int, g: Int -> Int)"));
  Alcotest.(check int) "an arrow carrying effects is one"
    1 (List.length (fields "type T 'e(f: Int -> Int ! 'e)"));
  Alcotest.(check int) "a positional pair is two fields"
    2 (List.length (fields "type P = P List Int"));
  (* A module bound to a lowercase name opens a type atom the first token
     cannot tell from a variable, so the payload used to end above it: the
     declaration read as a nullary constructor and `l.S` as the statement
     below. Both spellings of the payload read it now. *)
  Alcotest.(check int) "a type reached through a lowercase module"
    1 (List.length (fields "type T = T l.S"));
  Alcotest.(check int) "bracketed after a space, which always read it"
    1 (List.length (fields "type T (l.S)"));
  Alcotest.(check int) "and beside other atoms"
    3 (List.length (fields "type T = T l.S Int m.U"));
  (* A default still ends the type: `=` is not an arrow. *)
  Alcotest.(check int) "a field with a default"
    2 (List.length (fields "type T(f: Int -> Int, n: Int = 3)"))

(* A pattern carries a type wherever a pattern is written, including inside
   a constructor's payload -- which is where a decoder's result lands. *)
let test_annotated_payload_pattern () =
  let pat_of src =
    match parse src with
    | Match (_, (p, _, _) :: _) -> Ast.strip_pat p
    | e -> Alcotest.failf "no match pattern in: %s" (Ast.show e)
  in
  (* `show_pat` prints through an annotation, so these read the node. *)
  (match pat_of "match r with | Ok (v: T) -> 1" with
   | PConstr ("Ok", [PAnnot (PVar "v", _)]) -> ()
   | p -> Alcotest.failf "one payload: got %s" (Ast.show_pat p));
  (match pat_of "match r with | Ok (v: T, n) -> 1" with
   | PConstr ("Ok", [PTuple [PAnnot (PVar "v", _); PVar "n"]]) -> ()
   | p -> Alcotest.failf "inside a tuple payload: got %s" (Ast.show_pat p))

(* ── If / then / else ────────────────────────────────────────────────────── *)

let test_if () =
  e "basic"
    "if x then 1 else 0"
    (If (Var "x", Int 1, Int 0));
  e "nested"
    "if a then if b then 1 else 2 else 3"
    (If (Var "a", If (Var "b", Int 1, Int 2), Int 3));
  (* A missing `else` is `else ()`, so there is one conditional rather than
     two, and the branch is checked against Unit like any other. *)
  e "one-armed"
    "if x then f y"
    (If (Var "x", App (Var "f", Var "y"), Unit));
  e "one-armed does not reach across a line for its branch"
    "if x then f ()\ng ()"
    (If (Var "x", App (Var "f", Unit), Unit))

(* `unless` reads as `if` does, and keeps its branches in the order they
   were written: the first runs when the condition is false. *)
let test_unless () =
  e "basic"
    "unless x then 1 else 0"
    (Unless (Var "x", Int 1, Int 0));
  e "one-armed"
    "unless x then f y"
    (Unless (Var "x", App (Var "f", Var "y"), Unit));
  e "in an if's else"
    "if a then 1 else unless b then 2 else 3"
    (If (Var "a", Int 1, Unless (Var "b", Int 2, Int 3)))

(* ── Match ───────────────────────────────────────────────────────────────── *)

let test_match () =
  e "two cases"
    "match n with\n| 0 -> false\n| _ -> true"
    (Match (Var "n", [
      (Int 0, None, Bool false);
      (Wild,  None, Bool true);
    ]));
  e "guard"
    "match x with\n| n if n > 0 -> true\n| _ -> false"
    (Match (Var "x", [
      (PVar "n", Some (BinOp (">", Var "n", Int 0)), Bool true);
      (Wild,     None,                               Bool false);
    ]));
  (* `if` starts a guard (#142); `when`, the earlier spelling, is an
     error with a fix since #212. *)
  e "an if guard"
    "match x with\n| n if n > 0 -> true\n| _ -> false"
    (Match (Var "x", [
      (PVar "n", Some (BinOp (">", Var "n", Int 0)), Bool true);
      (Wild,     None,                               Bool false);
    ]));
  e "an if guard after a constructor pattern"
    "match r with\n| Ok n if n >= 1 -> n\n| _ -> 0"
    (Match (Var "r", [
      (PConstr ("Ok", [PVar "n"]), Some (BinOp (">=", Var "n", Int 1)), Var "n");
      (Wild, None, Int 0);
    ]));
  e "an if expression as a guard, in brackets"
    "match x with\n| n if (if a then n > 0 else n < 0) -> 1\n| _ -> 2"
    (Match (Var "x", [
      (PVar "n",
       Some (If (Var "a", BinOp (">", Var "n", Int 0),
                 BinOp ("<", Var "n", Int 0))),
       Int 1);
      (Wild, None, Int 2);
    ]));
  e "an if after the arrow is the body, not a guard"
    "match x with\n| n -> if a then 1 else 2"
    (Match (Var "x", [
      (PVar "n", None, If (Var "a", Int 1, Int 2));
    ]));
  e "an if guard on a match inside a handle arm"
    "handle body with\n| FS!read_file p k ->\n  match p with\n  | q if q == p -> k q\n  | _ -> k p"
    (Handle (Var "body", [
      Ast.EffectCase ([("FS!read_file", PVar "p")], "k",
        Match (Var "p", [
          (PVar "q", Some (BinOp ("==", Var "q", Var "p")), App (Var "k", Var "q"));
          (Wild, None, App (Var "k", Var "p"));
        ]));
    ]))

let test_constr_pats () =
  e "nullary"
    "match opt with\n| None -> 0\n| Some x -> x"
    (Match (Var "opt", [
      (PConstr ("None", []),          None, Int 0);
      (PConstr ("Some", [PVar "x"]), None, Var "x");
    ]));
  e "result"
    "match r with\n| Ok x -> x\n| Err e -> 0"
    (Match (Var "r", [
      (PConstr ("Ok",  [PVar "x"]), None, Var "x");
      (PConstr ("Err", [PVar "e"]), None, Int 0);
    ]))

(* ── Named constructor patterns ──────────────────────────────────────────── *)

let test_constr_named_pats () =
  e "named pattern"
    "match p with\n| Point(x = a, y = b) -> a"
    (Match (Var "p", [
      (PConstrNamed ("Point", [("x", PVar "a"); ("y", PVar "b")]), None, Var "a")
    ]));
  e "single named field pattern"
    "match c with\n| Circle(radius = r) -> r"
    (Match (Var "c", [
      (PConstrNamed ("Circle", [("radius", PVar "r")]), None, Var "r")
    ]));
  (* Bare identifiers against the name are the field list's puns; whether
     the constructor has that list is the declaration's to say, and the
     declaration may be in another file. *)
  e "bare identifiers stay undecided"
    "match p with\n| Point(x, y) -> x"
    (Match (Var "p", [
      (PConstrBare ("Point", ["x"; "y"]), None, Var "x")
    ]));
  (* A space before the bracket changes nothing (#231). A tuple payload of
     names is written in a bracket of its own. *)
  e "a space changes nothing"
    "match p with\n| Point (x, y) -> x"
    (parse "match p with\n| Point(x, y) -> x");
  e "a bracket of its own makes it a tuple"
    "match p with\n| Point ((x, y)) -> x"
    (Match (Var "p", [
      (PConstr ("Point", [PTuple [PVar "x"; PVar "y"]]), None, Var "x")
    ]));
  (* One identifier is left to the declaration too (#115): `Circle(r)` is
     the field `r` where `Circle` has one, and the payload where it has
     not. *)
  e "one identifier against the name stays undecided"
    "match c with\n| Circle(r) -> r"
    (Match (Var "c", [
      (PConstrBare ("Circle", ["r"]), None, Var "r")
    ]));
  e "and after a space (#231)"
    "match c with\n| Circle (r) -> r"
    (parse "match c with\n| Circle(r) -> r");
  e "with no bracket it is the payload"
    "match c with\n| Circle r -> r"
    (Match (Var "c", [
      (PConstr ("Circle", [PVar "r"]), None, Var "r")
    ]));
  e "a pun beside a named field"
    "match p with\n| Point(x, y = b) -> x"
    (Match (Var "p", [
      (PConstrNamed ("Point", [("x", PVar "x"); ("y", PVar "b")]), None, Var "x")
    ]));
  e "a pun after a named field"
    "match p with\n| Point(x = a, y) -> a"
    (Match (Var "p", [
      (PConstrNamed ("Point", [("x", PVar "a"); ("y", PVar "y")]), None, Var "a")
    ]));
  (* Anything that is not a bare name is a payload, and stays one. *)
  e "a wildcard is not a field name"
    "match p with\n| Point(_, y) -> y"
    (Match (Var "p", [
      (PConstr ("Point", [PTuple [Wild; PVar "y"]]), None, Var "y")
    ]))

(* A type or a constructor reached through the module that declares it. The
   module's name is uppercase for a standard library module and lowercase for
   a file, so both spellings have to parse. *)

let test_qualified_names () =
  e "a qualified constructor"
    "Test.Pass"
    (Qualified ("Test", Constr "Pass"));
  e "through a lowercase module name"
    "one.Live"
    (Qualified ("one", Constr "Live"));
  e "a qualified construction"
    "Foo.Conf(port = 1)"
    (Qualified ("Foo", ConstrApp ("Conf", [(Some "port", Int 1)], None)));
  e "a qualified constructor applied"
    "Foo.Wrap 3"
    (App (Qualified ("Foo", Constr "Wrap"), Int 3));
  (* A lowercase member is a value, and stays field access. *)
  e "a value is not a constructor"
    "one.thing"
    (Field (Var "one", "thing"));
  e "a qualified pattern"
    "match o with\n| Test.Pass s -> s"
    (Match (Var "o", [
      (PQualified ("Test", PConstr ("Pass", [PVar "s"])), None, Var "s")
    ]));
  e "a qualified pattern through a lowercase module"
    "match o with\n| one.Live -> 1"
    (Match (Var "o", [
      (PQualified ("one", PConstr ("Live", [])), None, Int 1)
    ]))

(* ── Fn (lambda) ─────────────────────────────────────────────────────────── *)

let test_fn () =
  e "one arg"
    "fn x -> x + 1"
    (Fn ([PVar "x"], BinOp ("+", Var "x", Int 1)));
  e "two args"
    "fn x y -> x + y"
    (Fn ([PVar "x"; PVar "y"], BinOp ("+", Var "x", Var "y")));
  e "wildcard arg"
    "fn _ -> 0"
    (Fn ([Wild], Int 0))

(* ── Sequencing in parentheses ──────────────────────────────────────────── *)

(* A contract clause is its own statement: it anchors at its keyword, so
   the line below it is the body rather than another argument. *)
let test_a_contract_clause_takes_a_call () =
  runs "a call in a precondition"
    "let even? n = n % 2 == 0\nlet half n =\n  requires even? n\n  n / 2\nhalf 8"
    "4";
  runs "a call in a postcondition"
    "let pos? n = n > 0\nlet inc n =\n  ensures pos? result\n  n + 1\ninc 1"
    "2";
  runs "a qualified call"
    "import List\nlet size xs =\n  requires List.length xs > 0\n  List.length xs\nsize [1, 2]"
    "2";
  runs "result as an argument"
    "import String\nlet shout s =\n  ensures String.length result > 0\n  \"%{s}!\"\nshout \"hi\""
    "hi!";
  (* The two shapes the blanket refusal of application was protecting. *)
  runs "a body that opens with a minus"
    "let f n =\n  requires n > 0\n  (-n)\nf 3"
    "-3";
  runs "a body that is a glob"
    "let f n =\n  requires n > 0\n  **/*.wand\nf 1"
    "**/*.wand";
  runs "a clause wrapping onto the line below"
    "let f n =\n  requires n > 0\n    && n < 10\n  n\nf 3"
    "3"

(* `result` is a name like any other, and only an `ensures` clause gives it
   a meaning of its own -- the value the body returned. #128: it was a
   keyword everywhere, so `let result = 1` was a parse error that did not
   say why. *)
let test_result_is_a_name () =
  runs "a binding" "let result = 1\nresult" "1";
  runs "a parameter" "let f result = result + 1\nf 2" "3";
  runs "an annotated parameter"
    "let f (result: String) = result\nf \"x\"" "x";
  runs "a fn" "(fn result -> result * 2) 4" "8";
  runs "a local binding"
    "let f x =\n  let result = x + 1;\n  result * 2\nf 3" "8";
  runs "in a pattern"
    "match Some 5 with\n| Some result -> result\n| None -> 0" "5";
  runs "a field and its pun"
    "type T(result: Int, n: Int)\nlet result = 4\nlet n = 1\n\
     let t = T(result, n)\nmatch t with\n| T(result, n) -> result + n + t.result" "9";
  runs "a map pun" "let {result} = {result = 7}\nresult" "7";
  (* Inside `ensures`, the contract's meaning wins over a binding further
     out: the clause reads the return value, not the outer `result`. *)
  runs "an outer binding does not reach the clause"
    "let result = 5\nlet h x =\n  ensures result == x\n  x\nh 3" "3";
  (* A parameter of the same definition is the one place the two meet, and
     the clause could not reach it, so it is refused. *)
  refuses "a parameter beside an ensures"
    "let h result =\n  ensures result > 0\n  result"
    "rename the parameter";
  refuses "one equation of several"
    "let h 0 = 0\nlet h result =\n  ensures result > 0\n  result"
    "rename the parameter";
  refuses "a fn"
    "let h = fn result ->\n  ensures result > 0\n  result"
    "rename the parameter";
  refuses "a local binding"
    "let g x =\n  let h result =\n    ensures result > 0\n    result;\n  h x"
    "rename the parameter";
  (* A `requires` clause alone is no conflict: nothing there means the
     return value. *)
  runs "a parameter beside a requires"
    "let h result =\n  requires result > 0\n  result\nh 3" "3"

(* A word the language keeps, where a name goes, says that it is one and
   what to write instead -- the same words wherever the name stands. *)
let test_a_reserved_word_is_named () =
  let says label src =
    refuses label src "'type' is a reserved word; use another name, such as `type_`"
  in
  says "a binding" "let type = 1";
  says "a parameter" "let f type = 1";
  says "a later parameter" "let f x type = 1";
  says "a parameter of a local function" "let g x =\n  let f type = 1;\n  f x";
  says "a fn" "let f = fn type -> 1";
  says "inside a tuple" "let f (a, type) = a";
  says "a match arm" "match 1 with\n| type -> 1";
  refuses "another word" "let in = 1" "'in' is a reserved word";
  refuses "a contract word" "let requires = 1" "'requires' is a reserved word";
  refuses "the other one" "let f ensures = 1" "'ensures' is a reserved word"

let test_paren_seq () =
  e "two statements"
    "(1; 2)"
    (Seq (Int 1, Int 2));
  (* Nested to the right, so every discarded statement is a Seq's own first
     child -- where the typechecker records its type for V-DROP1. *)
  e "three nest right"
    "(1; 2; 3)"
    (Seq (Int 1, Seq (Int 2, Int 3)));
  e "trailing semicolon"
    "(1; 2;)"
    (Seq (Int 1, Int 2));
  e "grouping parens unchanged"
    "(1)"
    (Int 1);
  e "in a function body"
    "fn x -> (x + 1; x * 2)"
    (Fn ([PVar "x"], Seq (BinOp ("+", Var "x", Int 1), BinOp ("*", Var "x", Int 2))))

(* ── `try` and the `with` below it ───────────────────────────────────────── *)

(* The hint for `try e with cases` is for someone writing OCaml, where that
   is one statement. It was owed on any following `with`, which made a
   top-level `with ... as ... ->` under a `try` unparseable -- a construct
   the reference gives four examples of. The layout rule decides now: a
   `with` still inside the statement gets the hint, one that opens a
   statement of its own is a resource bracket. *)

let parses label src =
  match (try Ok (parse_program src) with Parser.ParseError (_, m) -> Error m) with
  | Ok _ -> ()
  | Error m -> Alcotest.failf "%s: %s" label m

let test_try_then_with () =
  (* Still one statement, so the hint is still owed. *)
  refuses "same line" "let r = try f () with | Error e -> 1"
    "try takes no cases";
  refuses "indented past the try" "let h = 1\ntry h\n  with r as d -> h"
    "try takes no cases";
  (* Back at the `try`'s column, so it opens a statement of its own. *)
  parses "a resource bracket below" "let h = 1\ntry h\nwith h as d -> d";
  parses "a resource bracket alone" "with h as d -> d"

(* ── Suite ───────────────────────────────────────────────────────────────── *)

(* Equations for one function are a single definition, so they must be
   written together and agree on arity. Both used to be accepted silently:
   a later `let f` after a gap shadowed or merged depending on arity, and a
   differing arity started a fresh binding that shadowed the first. *)

let parse_error label src needle =
  match (try Ok (parse_program src) with
         | Parser.ParseError (_, m) -> Error m
         | Failure m -> Error m) with
  | Ok _ -> Alcotest.failf "%s: expected a parse error" label
  | Error m ->
    let contains hay nee =
      let hn = String.length hay and nn = String.length nee in
      let found = ref false in
      for i = 0 to hn - nn do
        if nn <= hn && String.sub hay i nn = nee then found := true
      done; !found
    in
    if not (contains m needle) then
      Alcotest.failf "%s: expected %S in error, got: %s" label needle m

(* ── Manifests ───────────────────────────────────────────────────────────── *)

(* Position is part of the grammar: a manifest a reader has to search for is
   worth no more than none, so it is the first item rather than an item that
   happens to come first by convention. *)

let test_manifest_parses () =
  let prog = parse_program "uses {Shell, FS.Write}\nlet x = 1\nx" in
  (match prog.Ast.manifest with
   | Some (labels, _) ->
     Alcotest.(check (list string)) "the declared effects"
       ["Shell"; "FS.Write"] (List.map fst labels);
     Alcotest.(check bool) "bare Shell has no allowlist" true
       (List.for_all (fun (_, allow) -> allow = None) labels)
   | None -> Alcotest.fail "expected a manifest");
  (* An empty one is a claim in its own right: this file touches nothing. *)
  (match (parse_program "uses {}\nlet x = 1\nx").Ast.manifest with
   | Some ([], _) -> ()
   | _ -> Alcotest.fail "expected an empty manifest")

(* One manifest word, however many tokens its spelling took. *)
let manifest_is label src expected =
  match (parse_program src).Ast.manifest with
  | Some (labels, _) ->
    Alcotest.(check (list (pair string (option (list string)))))
      label expected labels
  | None -> Alcotest.failf "%s: expected a manifest" label

let test_manifest_shell_allowlist () =
  let prog =
    parse_program
      "uses {Shell(git, docker-compose, node.js, g++, \"7zip\", /opt/bin/deploy), FS.Write}\nlet x = 1\nx"
  in
  (match prog.Ast.manifest with
   | Some ([("Shell", Some allow); ("FS.Write", None)], _) ->
     Alcotest.(check (list string)) "the binaries"
       ["git"; "docker-compose"; "node.js"; "g++"; "7zip"; "/opt/bin/deploy"]
       allow
   | _ -> Alcotest.fail "expected Shell(...) then FS.Write");
  parse_error "empty Shell()"
    "uses {Shell()}\nlet x = 1\nx"
    "Shell() admits nothing";
  parse_error "duplicate binary"
    "uses {Shell(git, git)}\nlet x = 1\nx"
    "already in this Shell(...) list";
  parse_error "args on another label"
    "uses {FS.Write(git)}\nlet x = 1\nx"
    "FS.Write takes no list in a manifest";
  (* A pattern that admits everything is the bare label at greater length,
     and the error says which one to write. *)
  parse_error "a bare star"
    "uses {Shell(*)}\nlet x = 1\nx"
    "admits everything";
  (* The lexer reads `docker-*` as three tokens and `*.example.com` as one
     glob. Both are one manifest word, and the parser joins whatever the
     spelling took. *)
  manifest_is "a trailing pattern"
    "uses {Shell(docker-*)}\nlet x = 1\nx"
    [("Shell", Some ["docker-*"])];
  manifest_is "a leading pattern"
    "uses {Shell(*-compose)}\nlet x = 1\nx"
    [("Shell", Some ["*-compose"])];
  manifest_is "a pattern with a path"
    "uses {Shell(./scripts/*)}\nlet x = 1\nx"
    [("Shell", Some ["./scripts/*"])]

let test_manifest_is_optional () =
  match (parse_program "let x = 1\nx").Ast.manifest with
  | None -> ()
  | Some _ -> Alcotest.fail "a file without one should have none"

let test_manifest_must_come_first () =
  parse_error "after another item"
    "let x = 1\nuses {Shell}\nx"
    "must be the first thing in the file";
  parse_error "a second manifest"
    "uses {Shell}\nlet x = 1\nuses {FS.Read}\nx"
    "already has one"

(* Comments and a shebang may precede it -- a note explaining why a script
   needs an effect belongs directly above the line granting it. *)
let test_manifest_may_follow_comments () =
  let prog = parse_program "-- deploys to prod\nuses {Shell}\nlet x = 1\nx" in
  match prog.Ast.manifest with
  | Some ([("Shell", None)], _) -> ()
  | _ -> Alcotest.fail "a comment above the manifest should be allowed"

let test_equation_contiguity () =
  parse_error "later equation after an intervening binding"
    "let f 0 = 0\nlet x = 1\nlet f 1 = 1\nf 0"
    "already defined above";
  parse_error "redefinition with a different arity"
    "let f 0 = 0\nlet x = 1\nlet f 1 2 = 3\nf 0"
    "already defined above";
  (* Consecutive equations remain one definition. *)
  ignore (parse_program "let fib 0 = 0\nlet fib 1 = 1\nlet fib n = n\nfib 3");
  (* Value bindings may still be rebound. *)
  ignore (parse_program "let x = 1\nlet x = 2\nx")

let test_equation_arity () =
  parse_error "arity differs inside a contiguous group"
    "let f 0 = 0\nlet f 1 2 = 3\nf 0"
    "every equation of a function must take the same number";
  parse_error "zero-parameter clause after a function clause"
    "let f 0 = 0\nlet f = 3\nf 0"
    "every equation of a function must take the same number"

(* A handler case that does not resume still had to name a continuation it
   would never use, which reads as an oversight rather than a decision. *)
let test_handler_continuation_binder () =
  let case src = Lexer.tokenize src |> Parser.parse_program in
  let ok label src =
    match case src with
    | _ -> ()
    | exception Parser.ParseError (_, m) -> Alcotest.failf "%s: %s" label m
  in
  ok "a named continuation" {|handle 1 with
| Shell!run c k -> k "x"|};
  ok "_ where the case does not resume" {|handle 1 with
| Shell!run c _ -> "x"|};
  ok "_ for both the argument and the continuation" {|handle 1 with
| Shell!run _ _ -> "x"|};
  (* Anything else still has to be one or the other. *)
  match case {|handle 1 with
| Shell!run _ 3 -> "x"|} with
  | _ -> Alcotest.fail "expected a parse error for a literal continuation"
  | exception Parser.ParseError (_, m) ->
    Alcotest.(check bool) "the message says what is allowed" true
      (let sub = "or _ if it is not resumed" in
       let n = String.length sub and t = String.length m in
       let rec at i = i + n <= t && (String.sub m i n = sub || at (i + 1)) in
       at 0)

(* An application crosses a line where the line below is indented past the
   definition it continues. wand does have a layout rule now, and this is
   it: indentation is what tells a continuation from a new definition.

   This used to be refused, with an error telling the reader to bracket it.
   The refusal was the honest thing to do while there was no rule -- an
   identifier starts a definition as readily as it continues one -- but it
   also meant a newline ended a statement at the top level and meant nothing
   inside brackets, which is two rules for one piece of punctuation and the
   reason a binding inside a block needed a `;` or an `in` that the same
   binding at the top level did not. *)
(* A `;` inside an unbracketed body ended the definition, and the indented
   lines below it became top-level statements. That parsed silently and ran
   in a surprising order -- `let go () = a; b; c` printed b, c, a -- and the
   only diagnostic was the `!`-naming lint reporting the opposite of the
   truth. It became a parse error that named the fix.

   Since #43 a newline there sequences the body, and the `;` now does too
   (#131): an author from OCaml ends each line with one, and that was the
   error an agent met most often in the authoring benchmark. What stays an
   error is a line that falls back inside the body's column. *)
let test_semicolon_body_without_parens () =
  let parse src = Lexer.tokenize src |> Parser.parse_program in
  let one_item label src name =
    match (parse src).Ast.items with
    | [TLImport _; TLLet (n, _, _); _] when n = name -> ()
    | items -> Alcotest.failf "%s: expected the import, %s and one statement, got %d items"
                 label name (List.length items)
    | exception Parser.ParseError (_, m) -> Alcotest.failf "%s: %s" label m
  in
  one_item "a ; between a body's statements sequences them"
    "import IO\nlet go () =\n  IO.println \"one\";\n  IO.println \"two\"\ngo ()\n" "go";
  one_item "after a binding's ; too (#131)"
    "import IO\nlet f x =\n  let a = x + 1;\n  IO.println \"a\";\n  a\nf 1\n" "f";
  one_item "a match arm's body"
    "import IO\nlet g o =\n  match o with\n  | Some n ->\n    IO.println \"arm\";\n    n + 1\n  | None -> 0\ng None\n" "g";
  one_item "a fn's body"
    "import IO\nlet h = fn x ->\n  IO.println \"fn\";\n  x * 2\nh 1\n" "h";
  let ok label src =
    match parse src with
    | _ -> ()
    | exception Parser.ParseError (_, m) -> Alcotest.failf "%s: %s" label m
  in
  (* The two spellings that must keep working. Bracket the body and it is a
     sequence; leave the statements on one line and `;` separates top-level
     items, which is how a `-e` one-liner and half the test suite are written. *)
  ok "bracketed, it is a sequence"
    "import IO\nlet go () = (\n  IO.println \"one\";\n  IO.println \"two\"\n)\ngo ()\n";
  ok "; separates items on one line"
    "let f b = match b with | true -> 1 | false -> 0; f true\n";
  ok "; then an item at the same column"
    "let a = 1;\nlet b = 2\nb\n";
  (* A binding is the case the newline already joined to its body, and the
     `;` now spells the same thing. The statements below it sit at the
     binding's own column, exactly as they do when a newline ends the
     value. *)
  ok "a binding's ; hands the rest to its body"
    "import String\nlet of_hex text =\n  let want = 4;\n  let lower = String.lower text;\n  String.length lower == want\n";
  (* A `with` opens an expression the way `let` and `match` do, so it is a
     body like any other. It was in neither `is_expr_start` nor
     `is_atom_start`, so the `;` above it ended the definition and the line
     fell through to the file -- and the formatter writes this shape. Found
     by the daily fuzzer. *)
  ok "a binding's ; hands the rest to a with"
    "import FS\nlet f! () =\n  let n = 1;\n  with FS.temp_dir \"t_\" as d -> n\n";
  ok "and to a with under a with"
    "import FS\nlet f! () =\n  let n = 1;\n  with FS.temp_dir \"a_\" as a ->\n  with FS.temp_dir \"b_\" as b -> n\n";
  (* One binding, and one item: what follows the `;` went into the body
     rather than becoming an item of the file. *)
  (match (parse
            "import String\nlet f t =\n  let a = 1;\n  let b = 2;\n  a + b\n").Ast.items with
   | [TLImport _; TLLet ("f", [_], _)] -> ()
   | items ->
     Alcotest.failf "expected the import and one binding, got %d items"
       (List.length items));
  (* A line that falls back inside the binding's column is not its body, so
     the `;` goes on ending the statement. *)
  parse_error "a dedented line after ; is still not the body"
    "import IO\nlet go () =\n  let a = IO.println \"one\";\n IO.println \"two\"\ngo ()\n"
    "put the body in parentheses"

(* A `;` that begins a line has the meaning of one at the end of the line
   above (#152). An agent wrote one on a line of its own after a binding
   whose value ends on a `match` arm, to the left of the arms, where no arm
   can hold it. It ended the definition, and the line below was refused as
   a statement of its own. *)
let test_a_semicolon_that_begins_a_line () =
  runs "after a match, on a line of its own (the issue's example)"
    "import Int\n\
     let run th =\n\
    \  let t = match Int.of_string th with\n\
    \    | Ok n -> n\n\
    \    | Error _ -> 0\n\
    \  ;\n\
    \  let u = t + 1;\n\
    \  u\n\
     run \"41\"" "42";
  runs "at the end of the last arm, as before"
    "import Int\n\
     let run th =\n\
    \  let t = match Int.of_string th with\n\
    \    | Ok n -> n\n\
    \    | Error _ -> 0;\n\
    \  let u = t + 1;\n\
    \  u\n\
     run \"41\"" "42";
  runs "after a handle"
    "let run () =\n\
    \  let t = handle 41 with\n\
    \    | return x -> x\n\
    \  ;\n\
    \  t + 1\n\
     run ()" "42";
  runs "after a plain value"
    "let run () =\n\
    \  let t = 41\n\
    \  ;\n\
    \  t + 1\n\
     run ()" "42";
  runs "at the start of the next statement"
    "let run () =\n\
    \  let t = 41\n\
    \  ; t + 1\n\
     run ()" "42";
  runs "between two statements of a body"
    "uses {IO}\n\
     import IO\n\
     let run () =\n\
    \  IO.print \"a\"\n\
    \  ;\n\
    \  IO.print \"b\"\n\
    \  ; 42\n\
     run ()" "42";
  let parse src = Lexer.tokenize src |> Parser.parse_program in
  let items label src n =
    match (parse src).Ast.items with
    | items when List.length items = n -> ()
    | items -> Alcotest.failf "%s: expected %d items, got %d" label n
                 (List.length items)
    | exception Parser.ParseError (_, m) -> Alcotest.failf "%s: %s" label m
  in
  (* A `;` level with the item's column is the file's separator, as it was,
     and so is a line level with it: the line below is an item of its
     own. *)
  items "a ; at the item's column ends the item"
    "let f x =\n  let t = x\n;\nf 1\n" 2;
  items "and a line at the item's column is an item"
    "let f x =\nlet t = x\n  ;\nf 1\n" 2;
  (* Between the members of an `implement`, a `;` that begins a line
     separates two of them, as it did. *)
  (match (parse
            "implement Ord Int =\n\
            \  let max a b =\n\
            \    let t = a\n\
            \    t\n\
            \    ; let min a b = b").Ast.items with
   | [Ast.TLImplement (im, _)] ->
     Alcotest.(check (list string)) "two members"
       ["max"; "min"] (List.map (fun (n, _, _, _) -> n) im.Ast.im_binds)
   | _ -> Alcotest.fail "expected one implementation"
   | exception Parser.ParseError (_, m) -> Alcotest.failf "implement: %s" m);
  (* A `;` left of the binding's column is not its body's, so it ends the
     definition, and the line below is refused as before. *)
  parse_error "a ; left of the binding still ends the definition"
    "let f x =\n  let t = x\n ;\n  t + 1\n"
    "the ';' above ended the definition"

(* A `;` at the end of a line inside a bracket, in a body that began a line
   of its own in that bracket (#119). The newline alone already ran the
   line below into the arm, and the `;` handed it to the block instead, so
   a `let` above the `;` reached nothing below it and the error was an
   unbound name two lines under its binding. *)
let test_a_semicolon_in_a_bracketed_arm () =
  let src ~none_first =
    "let show x = (\n\
    \  match x with\n"
    ^ (if none_first then "  | None -> 0\n" else "")
    ^ "  | Some v ->\n\
      \    let next = v * 2;\n\
      \    let more = next + 1;\n\
      \    more * 10\n"
    ^ (if none_first then "" else "  | None -> 0\n")
    ^ ")\n\
       show (Some 1)"
  in
  runs "the last arm (the issue's example)" (src ~none_first:true) "30";
  runs "an arm with one below it" (src ~none_first:false) "30";
  runs "with the newline, as before"
    "let show x = (\n\
    \  match x with\n\
    \  | None -> 0\n\
    \  | Some v ->\n\
    \    let next = v * 2\n\
    \    next + 1\n\
     )\n\
     show (Some 1)" "3";
  runs "statements of a branch in a bracket"
    "uses {IO}\n\
     import IO\n\
     (if true then\n\
    \  IO.print \"a\";\n\
    \  IO.print \"b\";\n\
    \  1\n\
     else 2)" "1";
  (* A line that falls back to the block's column is the block's, as it
     was: the arm holds `v * 2` and the block goes on with `99`. *)
  runs "a line left of the arm's body is the block's"
    "let show x = (\n\
    \  match x with\n\
    \  | None -> 0\n\
    \  | Some v ->\n\
    \    v * 2;\n\
    \  99\n\
     )\n\
     show (Some 1)" "99";
  (* The second part of #119 holds since #135: an arm level with the outer
     `match` goes to it, not to the inner one. *)
  runs "a nested match leaves the outer arm to the outer match"
    "let f x y =\n\
    \  match x with\n\
    \  | Some a ->\n\
    \    match y with\n\
    \    | [] -> a\n\
    \    | [h :: _] -> h\n\
    \  | _ -> 0\n\
     f (Some 1) []" "1"

(* A nested `match` with no brackets took every arm below it, the outer
   one's included, whatever their column (#135). An arm that begins a line
   left of the inner match's first arm now goes to the outer one. *)
let test_a_nested_match_ends_at_an_arm_to_its_left () =
  runs "the issue's example takes the outer arm"
    "import Int\n\
     let f args =\n\
    \  match args with\n\
    \  | [n] ->\n\
    \    match Int.of_string n with\n\
    \    | Ok x -> x\n\
    \    | Error _ -> 0\n\
    \  | _ -> 1\n\
     (f [], f [\"5\"], f [\"x\"])"
    "(1, 5, 0)";
  let two_outer = Match (Var "p", [
      (PTuple [PVar "a"; PVar "b"], None,
       Match (Var "a", [(Bool true, None, Int 1)]));
      (Wild, None, Int 2);
    ])
  in
  (* Before, this one typechecked: the outer match had its one arm, and the
     inner one took `| _ -> 2` as its second. The indentation says the
     opposite, and the parse now agrees with it. *)
  e "an arm level with the outer arms is the outer one's"
    "match p with\n| (a, b) ->\n  match a with\n  | true -> 1\n| _ -> 2"
    two_outer;
  e "inner arms indented past the outer ones stay inner"
    "match p with\n| (a, b) ->\n  match a with\n    | true -> 1\n    | _ -> 2"
    (Match (Var "p", [
       (PTuple [PVar "a"; PVar "b"], None,
        Match (Var "a", [(Bool true, None, Int 1); (Wild, None, Int 2)]))]));
  (* A `match` that ends the arm's line: its arms sit left of the keyword,
     so the keyword is not the anchor -- the first arm is. *)
  e "a match on the arm's line, arms below"
    "match p with\n| (a, b) -> match a with\n  | true -> 1\n| _ -> 2"
    two_outer;
  e "a one-line nested match"
    "match p with\n| (a, b) -> match a with | true -> 1\n| _ -> 2"
    two_outer;
  e "all on one line, the inner match takes the rest as before"
    "match p with | (a, b) -> match a with | true -> 1 | _ -> 2"
    (Match (Var "p", [
       (PTuple [PVar "a"; PVar "b"], None,
        Match (Var "a", [(Bool true, None, Int 1); (Wild, None, Int 2)]))]));
  e "a binding's match under an arm"
    "match p with\n| (a, b) ->\n  let y = match a with\n    | true -> 1\n    | _ -> 2\n  y\n| _ -> 3"
    (Match (Var "p", [
       (PTuple [PVar "a"; PVar "b"], None,
        Let (PVar "y",
             Match (Var "a", [(Bool true, None, Int 1); (Wild, None, Int 2)]),
             Var "y", LetBlock));
       (Wild, None, Int 3)]));
  (* Where nothing outside can take the arm, a ragged one reads as it did;
     inside a bracket the inner match runs to the bracket. *)
  e "a lone match with a ragged arm"
    "match a with\n  | true -> 1\n| _ -> 2"
    (Match (Var "a", [(Bool true, None, Int 1); (Wild, None, Int 2)]));
  e "a bracket holds the inner match"
    "match p with\n| (a, b) -> (match a with\n    | true -> 1\n  | _ -> 2)"
    (Match (Var "p", [
       (PTuple [PVar "a"; PVar "b"], None,
        Match (Var "a", [(Bool true, None, Int 1); (Wild, None, Int 2)]))]));
  (* A `handle` reads its arms the same way, and an outer arm below one
     was refused as an unknown handler case. *)
  runs "a handle under an arm gives back the outer arm"
    "import IO\n\
     let r opt =\n\
    \  match opt with\n\
    \  | Some n ->\n\
    \    handle IO.println \"x\" with\n\
    \    | IO!println _ k -> k ()\n\
    \    | return _ -> n\n\
    \  | None -> 0\n\
     (r (Some 4), r None)"
    "(4, 0)"

(* A `then` or `else` branch is a body like the others (#137): where it
   begins a line of its own it holds one statement per line, and it ends
   at a line that falls back left of it or at the `else`. Before, the
   lines were one call, the first applied to the second. *)
let test_an_if_branch_holds_statements () =
  let issue_example label src =
    match (parse_program src).Ast.items with
    | [TLLet ("main!", [_], _)] -> ()
    | items -> Alcotest.failf "%s: expected one definition, got %d items"
                 label (List.length items)
    | exception Parser.ParseError (_, m) -> Alcotest.failf "%s: %s" label m
  in
  issue_example "the issue's first example"
    "let main! args =\n\
    \  match args with\n\
    \  | [dir, n] ->\n\
    \    if !(Regex.match? num n) then\n\
    \      IO.println_err \"N must be a whole number of 0 or more\"\n\
    \      Proc.exit 2\n\
    \    else if !(FS.dir? (Path.of_string dir)) then\n\
    \      IO.println_err \"not a directory: %{dir}\"\n\
    \      Proc.exit 1\n\
    \    else\n\
    \      0\n\
    \  | _ -> 2\n";
  issue_example "the issue's second example, with a let in the else branch"
    "let main! args =\n\
    \  match args with\n\
    \  | [dir] ->\n\
    \    if !(FS.dir? (Path.of_string dir)) then\n\
    \      IO.println_err \"not a directory: %{dir}\"\n\
    \      Proc.exit 1\n\
    \    else\n\
    \      let out = $(cd %{dir} && find . -type f);\n\
    \      IO.println out\n\
    \      0\n\
    \  | _ -> 2\n";
  let ab = Seq (Var "a", Var "b") in
  e "both branches on lines of their own"
    "if c then\n  a\n  b\nelse\n  d\n  f"
    (If (Var "c", ab, Seq (Var "d", Var "f")));
  e "an else at the branch's column ends it"
    "if c then\n  a\n  b\n  else d"
    (If (Var "c", ab, Var "d"));
  e "an else if"
    "if c then\n  a\n  b\nelse if d then\n  x\n  y\nelse z"
    (If (Var "c", ab, If (Var "d", Seq (Var "x", Var "y"), Var "z")));
  e "a ; at the line end continues the branch, as in #131"
    "if c then\n  a;\n  b\nelse d"
    (If (Var "c", ab, Var "d"));
  e "a let in the branch"
    "if c then a\nelse\n  let x = 1;\n  x + 2"
    (If (Var "c", Var "a",
         Let (PVar "x", Int 1, BinOp ("+", Var "x", Int 2), LetBlock)));
  e "an if with no else"
    "if c then\n  a\n  b"
    (If (Var "c", ab, Unit));
  e "unless reads its branch the same way"
    "unless c then\n  a\n  b"
    (Unless (Var "c", ab, Unit));
  (* On the `then` or `else` line the branch is one expression, as a body
     on the `=` line is, so the line below goes on being its argument. *)
  e "a branch on the then line stays one expression"
    "if c then f\n  x\nelse y"
    (If (Var "c", App (Var "f", Var "x"), Var "y"));
  e "a branch on the else line stays one expression"
    "if c then a else f\n  x"
    (If (Var "c", Var "a", App (Var "f", Var "x")));
  e "a line that opens with an operator continues the statement"
    "if c then\n  a\n  |> f\nelse d"
    (If (Var "c", BinOp ("|>", Var "a", Var "f"), Var "d"));
  runs "a line back at the if's column follows the if"
    "let f c =\n  if c then\n    ()\n    ()\n  5\n\
     let g c =\n  if c then\n    1\n    2\n  else\n    3\n    4\n\
     (f true, g true, g false)"
    "(5, 2, 4)";
  runs "an if as the value of a let"
    "let f c =\n  let x = if c then\n      0\n      1\n    else\n      2\n  x + 1\n\
     (f true, f false)"
    "(2, 3)";
  runs "an if in an arm, and the next arm"
    "let f o =\n  match o with\n  | Some n ->\n    if n > 0 then\n      0\n      n\n    else\n      0\n      0 - n\n  | None -> 0\n\
     (f (Some 3), f (Some (0 - 2)), f None)"
    "(3, 2, 0)"

let test_indented_continuation () =
  let parse src = Lexer.tokenize src |> Parser.parse_program in
  let ok label src =
    match parse src with
    | _ -> ()
    | exception Parser.ParseError (_, m) -> Alcotest.failf "%s: %s" label m
  in
  ok "an indented application continues"
    "let add a b = a + b\nlet f x =\n  add\n    x\n    1\n";
  (* Back at the definition's own column it is a new definition, not a
     continuation -- which is the half of the rule that has to hold for a
     file of definitions to read as one. *)
  ok "a line at the same column starts a definition"
    "let a = 1\nlet b = 2\nb\n";
  (* And a whole file indented consistently is a layout choice, not one
     enormous application. *)
  ok "consistently indented items stay separate"
    "type C = R | G\n     let f c = match c with | R -> 1 | G -> 2\n     f R\n";
  (* Everything that legitimately spans lines must still parse. *)
  ok "a pipeline continuation" "let n = xs\n  |> f\n";
  ok "if/else across lines" "let f x = if x then\n  1\n  else 2\n";
  ok "a list across lines" "let xs = [\n  1,\n  2\n]\n";
  ok "a let..in body" "let f x =\n  let y = 1 in\n  y\n";
  ok "multi-equation clauses" "let g 0 = 1\nlet g n = 2\n";
  (* A whole file indented is a layout choice, not a mistake. Only a bare
     expression is the shape a stray argument takes, so only that is
     rejected -- a rule that fired on correct code would teach a reader to
     stop reading errors. *)
  ok "an indented definition" "let a = 1\n     let b = 2\n     b\n";
  ok "definitions separated by ;" "let f b = match b with | true -> 1 | false -> 0; f true"


(* ── Effects in a written type ───────────────────────────────────────────── *)

(* The printer emits four shapes; the grammar has to read all four back, or a
   signature `wand t` reports is not one you can paste into an annotation. *)

let te_of src =
  match parse_program src with
  | { items = [TLLet (_, _, Ast.Annot (te, _))]; _ } -> te
  | _ -> Alcotest.failf "expected one annotated let, from: %s" src

let ann ty = Printf.sprintf "let f : %s = g" ty

let test_written_effects_shapes () =
  Alcotest.(check bool) "a labelled set" true
    (te_of (ann "Unit -> String ! {Shell}")
     = TEFun (TEName "Unit", TEName "String",
              Some { te_labels = ["Shell"]; te_var = None }));
  Alcotest.(check bool) "several labels, dotted" true
    (te_of (ann "Unit -> String ! {FS.Read, Shell}")
     = TEFun (TEName "Unit", TEName "String",
              Some { te_labels = ["FS.Read"; "Shell"]; te_var = None }));
  Alcotest.(check bool) "a variable alone" true
    (te_of (ann "'a -> 'a ! 'e")
     = TEFun (TEVar ("a", None), TEVar ("a", None),
              Some { te_labels = []; te_var = Some "e" }));
  Alcotest.(check bool) "labels and a tail" true
    (te_of (ann "Unit -> Unit ! {Shell | 'e}")
     = TEFun (TEName "Unit", TEName "Unit",
              Some { te_labels = ["Shell"]; te_var = Some "e" }));
  Alcotest.(check bool) "nothing written stays inferred" true
    (te_of (ann "Int -> Int")
     = TEFun (TEName "Int", TEName "Int", None))

(* Only the innermost arrow carries them, as in an inferred type: supplying
   one argument of several does nothing until the last arrives. *)
let test_written_effects_land_on_the_inner_arrow () =
  Alcotest.(check bool) "a curried type" true
    (te_of (ann "Int -> Int -> Int ! {IO}")
     = TEFun (TEName "Int",
              TEFun (TEName "Int", TEName "Int",
                     Some { te_labels = ["IO"]; te_var = None }),
              None));
  (* Parenthesised, the effects belong to the argument's own arrow. *)
  Alcotest.(check bool) "an effectful argument" true
    (te_of (ann "(Unit -> Int ! 'e) -> Int ! 'e")
     = TEFun (TEFun (TEName "Unit", TEName "Int",
                     Some { te_labels = []; te_var = Some "e" }),
              TEName "Int",
              Some { te_labels = []; te_var = Some "e" }))

let () =
  Alcotest.run "Parser" [
    "written effects", [
      Alcotest.test_case "the four shapes"     `Quick test_written_effects_shapes;
      Alcotest.test_case "innermost arrow"     `Quick test_written_effects_land_on_the_inner_arrow;
    ];
    "a binding in a block", [
      Alcotest.test_case "binds for the rest"   `Quick test_a_binding_in_a_block;
      Alcotest.test_case "in is unchanged"      `Quick test_the_in_form_is_unchanged;
      Alcotest.test_case "a dead binding lives" `Quick test_a_dead_binding_becomes_live;
      Alcotest.test_case "cannot end a block"   `Quick test_a_block_cannot_end_with_a_binding;
    ];
    "a type on a pattern", [
      Alcotest.test_case "every position"   `Quick test_pattern_annotation;
      Alcotest.test_case "cons still fails" `Quick test_the_cons_mistake_still_reports;
      Alcotest.test_case "commas before cons" `Quick test_commas_before_cons;
      Alcotest.test_case "a ':' for cons, the fix" `Quick test_cons_colon_fix;
    ];
    "layout", [
      Alcotest.test_case "indented continuation" `Quick test_indented_continuation;
      Alcotest.test_case "; body without parens" `Quick test_semicolon_body_without_parens;
      Alcotest.test_case "a ; that begins a line" `Quick
        test_a_semicolon_that_begins_a_line;
      Alcotest.test_case "a ; in a bracketed arm" `Quick
        test_a_semicolon_in_a_bracketed_arm;
      Alcotest.test_case "a nested match ends at an arm to its left" `Quick
        test_a_nested_match_ends_at_an_arm_to_its_left;
      Alcotest.test_case "an if branch holds statements" `Quick
        test_an_if_branch_holds_statements;
    ];
    "handler cases", [
      Alcotest.test_case "continuation binder" `Quick test_handler_continuation_binder;
    ];
    "literals", [
      Alcotest.test_case "literals"        `Quick test_lits;
      Alcotest.test_case "domain literals" `Quick test_domain_lits;
    ];
    "expressions", [
      Alcotest.test_case "variables"    `Quick test_vars;
      Alcotest.test_case "unary"        `Quick test_unary;
      Alcotest.test_case "binop"        `Quick test_binop;
      Alcotest.test_case "precedence"   `Quick test_precedence;
      Alcotest.test_case "pipeline"     `Quick test_pipeline;
      Alcotest.test_case "logical"      `Quick test_logical;
      Alcotest.test_case "parens"       `Quick test_parens;
      Alcotest.test_case "application"  `Quick test_app;
      Alcotest.test_case "program newlines" `Quick test_program_newlines;
      Alcotest.test_case "rewind keeps bracket depth" `Quick
        test_rewind_keeps_bracket_depth;
      Alcotest.test_case "bracketed payload stops at the line end" `Quick
        test_a_bracketed_payload_stops_at_the_line_end;
      Alcotest.test_case "constructor payload stops at the line end" `Quick
        test_a_constructor_payload_stops_at_the_line_end;
      Alcotest.test_case "tuple"        `Quick test_tuple;
      Alcotest.test_case "list"         `Quick test_list;
      Alcotest.test_case "brace map literal" `Quick test_brace_map_literal;
      Alcotest.test_case "brace map pattern" `Quick test_brace_map_pattern;
      Alcotest.test_case "brace import destructure" `Quick test_brace_import_destructure;
      Alcotest.test_case "a literal binder is a top-level item" `Quick
        test_a_literal_binder_is_a_top_level_item;
      Alcotest.test_case "an import ends at its name" `Quick
        test_an_import_statement_ends_at_its_name;
      Alcotest.test_case "a stray in names its binding" `Quick
        test_a_stray_in_names_the_binding_it_wants;
      Alcotest.test_case "constr app"    `Quick test_constr_app;
      Alcotest.test_case "constr positional" `Quick test_constr_positional;
      Alcotest.test_case "constr bracket holds a block" `Quick
        test_constr_bracket_holds_a_block;
      Alcotest.test_case "constr positional patterns" `Quick test_constr_positional_patterns;
      Alcotest.test_case "or-patterns" `Quick test_or_patterns;
      Alcotest.test_case "handler cases"  `Quick test_handler_arm_operations;
      Alcotest.test_case "field"        `Quick test_field;
    ];
    "manifests", [
      Alcotest.test_case "parses"          `Quick test_manifest_parses;
      Alcotest.test_case "shell allowlist" `Quick test_manifest_shell_allowlist;
      Alcotest.test_case "optional"        `Quick test_manifest_is_optional;
      Alcotest.test_case "must come first" `Quick test_manifest_must_come_first;
      Alcotest.test_case "after comments"  `Quick test_manifest_may_follow_comments;
    ];
    "multi-equation", [
      Alcotest.test_case "contiguity"   `Quick test_equation_contiguity;
      Alcotest.test_case "arity"        `Quick test_equation_arity;
    ];
    "constructs", [
      Alcotest.test_case "let"          `Quick test_let;
      Alcotest.test_case "try then with" `Quick test_try_then_with;
      Alcotest.test_case "record update" `Quick test_record_update;
      Alcotest.test_case "annotated payload" `Quick test_annotated_payload_pattern;
      Alcotest.test_case "local multi-equation" `Quick test_local_multi_equation;
      Alcotest.test_case "a call is not another equation" `Quick
        test_a_call_is_not_another_equation;
      Alcotest.test_case "a bracket takes the steps a block takes" `Quick
        test_a_bracket_takes_the_steps_a_block_takes;
      Alcotest.test_case "if"           `Quick test_if;
      Alcotest.test_case "unless"       `Quick test_unless;
      Alcotest.test_case "match"        `Quick test_match;
      Alcotest.test_case "constr pats"       `Quick test_constr_pats;
      Alcotest.test_case "constr named pats" `Quick test_constr_named_pats;
      Alcotest.test_case "keyword field names" `Quick test_keyword_field_names;
      Alcotest.test_case "named field arrow" `Quick test_named_field_arrow;
      Alcotest.test_case "interface/implement" `Quick test_interface_and_implement;
      Alcotest.test_case "a member's doc" `Quick test_a_member_carries_its_doc;
      Alcotest.test_case "qualified names"  `Quick test_qualified_names;
      Alcotest.test_case "fn"           `Quick test_fn;
      Alcotest.test_case "paren seq"    `Quick test_paren_seq;
      Alcotest.test_case "a contract clause takes a call" `Quick
        test_a_contract_clause_takes_a_call;
      Alcotest.test_case "result is a name" `Quick test_result_is_a_name;
      Alcotest.test_case "a reserved word is named" `Quick
        test_a_reserved_word_is_named;
    ];
  ]
