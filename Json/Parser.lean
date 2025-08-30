
inductive JsonValue where
  | null
  | undefined
  | bool (b : Bool)
  | integer (i : Int)
  | float (f : Float)
  | string (s : String)
  | array (a : List JsonValue)
  | object (o : List (String × JsonValue))

structure SourcePosition where
  startOffset : Nat
  endOffset : Nat
  deriving Repr

structure ParserInput where
  string : String
  location : SourcePosition
  deriving Repr

inductive ParserResult (α: Type) where
  | success (rest: ParserInput) (value: α)
  | error (message: String) (pos: SourcePosition)
  deriving Repr

class Parser (α : Type) where
  parse : ParserInput -> ParserResult α 
  

def parse_char (e: Char): Parser Char where
  parse input :=
    match input.string.toList with
      | [] => ParserResult.error "Expected non-empty string." input.location
      | c :: rest => 
        if c == e then
          let new_location := SourcePosition.mk 
            (input.location.startOffset + 1) 
            (input.location.endOffset + 1)
          ParserResult.success (ParserInput.mk (String.mk rest) new_location) c
        else
          ParserResult.error s!"Expected character '{e}' got '{c}'." input.location

def parse_string (expected: String): Parser String where
  parse input := 
    let got := input.string.take expected.length
    if got == expected then
      let new_location := SourcePosition.mk 
        (input.location.startOffset + expected.length) 
        (input.location.endOffset + expected.length)
      ParserResult.success 
        (ParserInput.mk (input.string.drop expected.length) new_location) 
        expected
    else
      ParserResult.error s!"Expected '{expected}' but got '{got}'." input.location
