{
module PascaLex (Token(..),AlexPosn(..),getAPosn,getALine,getACol,scanTokens) where
}

%wrapper "posn"

tokens :-
  <0> $white+ ;
  <0> \; {\p _ -> TK_SEP p}
  <0> \#.* {\p _ -> TK_COM p}
  <0> [1-9][0-9]* {\p s -> TK_INT p (read s)}
  <0> 0 {\p _ -> TK_INT p 0}
  <0> print {\p _ -> TK_PRINT p}
  <0> ask {\p _ -> TK_ASK p}
  <0> if {\p _ -> TK_IF p}
  <0> then {\p _ -> TK_THEN p}
  <0> else {\p _ -> TK_ELSE p}
  <0> [a-z]+ {\p s -> TK_VAR s}
  <0> \{ {\p _ -> TK_LBRAC p}
  <0> \} {\p _ -> TK_RBRAC p}
  <0> \( {\p _ -> TK_LPAR p}
  <0> \) {\p _ -> TK_RPAR p}
  <0> \+ {\p _ -> TK_ADD p}
  <0> \- {\p _ -> TK_SUB p}
  <0> \* {\p _ -> TK_MULT p}
  <0> \/ {\p _ -> TK_DIV p}
  <0> \= {\p _ -> TK_EQU p}
  <0> \% {\p _ -> TK_MOD p}

{
data Token
  = TK_INT AlexPosn Integer
  | TK_VAR String
  | TK_PRINT AlexPosn
  | TK_SEP AlexPosn
  | TK_ADD AlexPosn
  | TK_SUB AlexPosn
  | TK_MULT AlexPosn
  | TK_DIV AlexPosn
  | TK_LPAR AlexPosn
  | TK_RPAR AlexPosn
  | TK_COM AlexPosn
  | TK_EQU AlexPosn
  | TK_ASK AlexPosn
  | TK_LBRAC AlexPosn
  | TK_RBRAC AlexPosn
  | TK_IF AlexPosn
  | TK_THEN AlexPosn
  | TK_ELSE AlexPosn
  | TK_MOD AlexPosn

  deriving (Eq,Show)

scanTokens = alexScanTokens

getAPosn :: Token -> AlexPosn
getAPosn (TK_INT p _) = p
getAPosn (TK_PRINT p) = p
getAPosn (TK_SEP p) = p
getAPosn (TK_ADD p) = p
getAPosn (TK_SUB p) = p
getAPosn (TK_MULT p) = p
getAPosn (TK_DIV p) = p
getAPosn (TK_LPAR p) = p
getAPosn (TK_RPAR p) = p
getAPosn (TK_COM p) = p
getAPosn (TK_EQU p) = p
getAPosn (TK_ASK p) = p
getAPosn (TK_LBRAC p) = p
getAPosn (TK_RBRAC p) = p
getAPosn (TK_IF p) = p
getAPosn (TK_THEN p) = p
getAPosn (TK_ELSE p) = p
getAPosn (TK_MOD p) = p
getAPosn _ = error "getAPosn : unimplemented yet"

getALine :: AlexPosn -> Int
getALine (AlexPn _ l _) = l

getACol :: AlexPosn -> Int
getACol (AlexPn _ _ c) = c
}
