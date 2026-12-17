import Unfurl

namespace SExpr

inductive Token where
  | LParen
  | RParen
  | Identifier (ident : String.Slice)
  | String (s : String.Slice)
  | Integer (i : Int)
  | Eof

deriving instance BEq for Token

instance : ToString Token where
  toString tok :=
    match tok with
    | .LParen => "Lparen"
    | .RParen => "Rparen"
    | .Identifier id => s!"Identifier({id})"
    | .String s => s!"String({s})"
    | .Integer i => s!"Integer({i})"
    | .Eof => "Eof"

inductive LexError where
  | UnrecognizedChar (c : Char)
  | MalformedAtom (lexeme : String.Slice)

deriving instance BEq for LexError

instance : ToString LexError where
  toString err :=
    match err with
    | .UnrecognizedChar c => s!"UnrecognizedChar({c})"
    | .MalformedAtom lexeme => s!"MalformedAtom({lexeme})"

def atom_c? (c : Char) : Bool :=
  match c with
  | '-' | '_' | '"' => true
  | _ => c.isAlphanum

partial def iter (input : String.Slice) (len : Nat) : Option String.Slice :=
  let maybe_c : Option Char := (input.drop len).front?
  let maybe_c := Option.filter atom_c? maybe_c
  match maybe_c with
  | .none => pure (input.take len)
  | .some _ => iter input (len + 1)

def gather_atom (input : String.Slice) : Option String.Slice :=
  iter input 0 |> Option.filter λ s => not (String.Slice.isEmpty s)

def ident_start_c? (c : Char) : Bool :=
  (c == '_') || c.isAlpha

def ident_body_c? (c : Char) : Bool :=
  ident_start_c? c || c.isDigit

def good_ident? (s : String.Slice) : Bool :=
  match s.front? with
  | .none => false
  | .some _ => s.all ident_body_c?

def parse_atom (input : String.Slice) (start : Char) : Except LexError (Token × String.Slice) :=
  match gather_atom input with
  | .none => throw (.UnrecognizedChar start)
  | .some s => pure s
    >>= λ s =>
      if good_ident? s then pure (.Identifier s, input.drop s.length) -- length is deprecated somehow
      else throw (.MalformedAtom s)

def next_token (input : String.Slice) : Except LexError (Token × String.Slice) := do
  let input := input.dropWhile Char.isWhitespace
  let c ← match input.front? with
  | .some c => pure c
  | .none => return (.Eof, input)
  match c with
  | '(' => pure (.LParen, input.drop 1)
  | ')' => pure (.RParen, input.drop 1)
  | _ => parse_atom input c

end SExpr

structure SExpr.LexerTestSpec where
  name : String
  input : String
  expected : Except LexError Token

inductive PassFail where
  | pass
  | fail

structure SExpr.LexerTestResult extends LexerTestSpec where
  status : PassFail
  actual : Except LexError Token

instance : ToString PassFail where
  toString status :=
    match status with
    | .pass => "Pass"
    | .fail => "Fail"

def SExpr.test_expect_eq (e1 e2 : Except LexError Token) : Bool :=
  match e1, e2 with
  | .ok tok1, .ok tok2 => tok1 == tok2
  | .error err1, .error err2 => err1 == err2
  | _, _ => false

def SExpr.run_test (spec : LexerTestSpec) : LexerTestResult :=
  let actual := next_token spec.input
    |> Except.map Prod.fst
  let status := if test_expect_eq spec.expected actual then .pass else .fail
  { toLexerTestSpec := spec, status, actual }

def main : IO Unit :=
  IO.println s!"Hello, {hello}!"
