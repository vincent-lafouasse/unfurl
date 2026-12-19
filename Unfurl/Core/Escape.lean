module

public import Unfurl.Core.Cursor

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

public def isSimpleEscape (b : UInt8) : Bool :=
  sorry

public def isHexDigit (b : UInt8) : Bool :=
  sorry

-- l is at the backslash; on success, the returned cursor is past the escape
public def validate (l : Cursor) : Except Error Cursor :=
  sorry

end Escape
