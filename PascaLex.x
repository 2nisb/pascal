{
module PascaLex (Token(..),TokenName(..),AlexPosn(..),getTPosn,getTLine,getTCol,getALine,getACol,scanTokens) where
}

%wrapper "posn"

tokens :-
  <0> $white+ ;
  <0> \; {\p _ -> TK p SEP}
  <0> \#.* {\p _ -> TK p COM}
  <0> [1-9][0-9]* {\p s -> TK p (INT (read s))}
  <0> 0 {\p _ -> TK p (INT 0)}
  <0> print {\p _ -> TK p PRINT}
  <0> ask {\p _ -> TK p ASK}
  <0> if {\p _ -> TK p IF}
  <0> then {\p _ -> TK p THEN}
  <0> else {\p _ -> TK p ELSE}
  <0> while {\p _ -> TK p WHILE}
  <0> int {\p _ -> TK p TYPE_INT}
  <0> bool {\p _ -> TK p TYPE_BOOL}
  <0> True {\p _ -> TK p TRUE}
  <0> False {\p _ -> TK p FALSE}
  <0> list {\p _ -> TK p TYPE_LIST}
  <0> [a-z]+ {\p s -> TK p (VAR s)}
  <0> \{ {\p _ -> TK p LBRAC}
  <0> \} {\p _ -> TK p RBRAC}
  <0> \( {\p _ -> TK p LPAR}
  <0> \) {\p _ -> TK p RPAR}
  <0> \[ {\p _ -> TK p LBRAK}
  <0> \] {\p _ -> TK p RBRAK}
  <0> \, {\p _ -> TK p COMMA}
  <0> \+ {\p _ -> TK p PLUS}
  <0> \- {\p _ -> TK p MINUS}
  <0> \* {\p _ -> TK p MULT}
  <0> \/ {\p _ -> TK p DIV}
  <0> \= {\p _ -> TK p EQU}
  <0> \=\= {\p _ -> TK p TEST_EQU}
  <0> \< {\p _ -> TK p TEST_LOWER}
  <0> \> {\p _ -> TK p TEST_GREATER}
  <0> \!\= {\p _ -> TK p TEST_NON_EQU}

{
data Token = TK AlexPosn TokenName deriving (Eq,Show)

data TokenName
  = INT Integer
  | VAR String
  | PRINT
  | SEP
  | PLUS
  | MINUS
  | MULT
  | DIV
  | LPAR
  | RPAR
  | COM
  | EQU
  | ASK
  | LBRAC
  | RBRAC
  | IF
  | THEN
  | ELSE
  | MOD
  | WHILE
  | TYPE_INT
  | TYPE_BOOL
  | TRUE
  | FALSE
  | RBRAK
  | LBRAK
  | COMMA
  | TYPE_LIST
  | TEST_EQU
  | TEST_GREATER
  | TEST_LOWER
  | TEST_NON_EQU

  deriving (Eq,Show)

scanTokens = alexScanTokens

getTPosn :: Token -> AlexPosn
getTPosn (TK p _) = p

getALine :: AlexPosn -> Int
getALine (AlexPn _ l _) = l

getTLine :: Token -> Int
getTLine = getALine . getTPosn

getACol :: AlexPosn -> Int
getACol (AlexPn _ _ c) = c

getTCol :: Token -> Int
getTCol = getACol . getTPosn
}
