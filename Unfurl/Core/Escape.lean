module

public import Unfurl.Core.Lexer

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

public def isSimpleEscape (b : UInt8) : Bool :=
  sorry

public def isHexDigit (b : UInt8) : Bool :=
  sorry

-- l is at the backslash; on success, the returned lexer is past the escape
public def validate (l : Lexer) : Except Error Lexer :=
  sorry

end Escape
