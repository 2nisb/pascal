{
module PascalParser(parseProgram,ParseResult)

where

import PascaLex

}

%name parse
%tokentype { Token }
%error { parseError }

%token
  print {TK _ PRINT}
  ';' {TK _ SEP}
  integer {TK _ (INT $$)}
  '+' {TK _ PLUS}
  '-' {TK _ MINUS}
  '*' {TK _ MULT}
  '/' {TK _ DIV}
  '(' {TK _ LPAR}
  ')' {TK _ RPAR}
  com {TK _ COM}
  var {TK _ (VAR $$)}
  '=' {TK _ EQU}
  ask {TK _ ASK}
  '{' {TK _ LBRAC}
  '}' {TK _ RBRAC}
  if {TK _ IF}
  then {TK _ THEN}
  else {TK _ ELSE}
  '%' {TK _ MOD}
  
%left '+' '-'
%left '*' '/'
%left '(' ')'
%left '{' '}'
%%
Program : Linst {$1 ++ "\tSTOP\n"}

Linst : Inst {$1}
  | Linst Inst {$1 ++ $2}

Inst : Print ';' {$1}
  | ';' { "" }
  | Com {$1}
  | Declare ';' {$1}
  | Ask ';' {$1}
  | '{' Linst '}' {$2}
  | IfThenElse ';' {$1}

Com : com {""}

Print : print Expr {
  ";/ print...\n" 
  ++ $2 ++ "\tOUT\n"
  }

Declare : var '=' integer {
  $1 ++ "\tDS\t" ++ "1\n" 
  ++ "\tPUSH\t" ++ $1 ++ "\n" 
  ++ "\tPUSH\t" ++ (show $3) ++ "\n" 
  ++ "\tSTORE\t" ++ "\n"
  }

Ask : ask var {
  $2 ++ "\tDS\t" ++ "1\n" 
  ++ "\tPUSH\t" ++ $2 ++ "\n" 
  ++ "\tIN\n" ++ "\tSTORE\t" ++ "\n"
  }

IfThenElse : if Expr then Inst else Inst {
  $2 ++ "\n" 
  ++ "\tBEZ\t" ++ "labelse\t" ++ "\n" 
  ++ $4 ++ "\n" 
  ++ "\tPUSH\t" ++ "labfin\t" ++ "\n"
  ++ "\tGOTO\t" ++ "\n"
  ++ "labelse" ++ "\tEQU *\t" ++ "\n"
  ++ $6 ++ "\n"
  ++ "labfin" ++ "\tEQU *\t" ++ "\n"
  }

Expr : integer {"\tPUSH\t" ++ (show $1) ++ "\n"}
| Expr '+' Expr {$1 ++ $3 ++ "\tADD\t" ++ "\n"}
| Expr '-' Expr {$1 ++ $3 ++ "\tSUB\t" ++ "\n"}
| Expr '*' Expr {$1 ++ $3 ++ "\tMUL\t" ++ "\n"}
| Expr '/' Expr {$1 ++ $3 ++ "\tDIV\t" ++ "\n"}
| '(' Expr ')' {$2}
| '-' Expr {
  "\tPUSH\t" ++ "0" ++ "\n" 
  ++ $2 ++ "\tSUB\t" ++ "\n"
  }
| var {
  "\tPUSH\t" ++ $1 ++ "\n" 
  ++ "\tLOAD\t" ++ "\n"
  }
  -- $1 - $3 * ($1 / $3)
| Expr '%' Expr {$1 ++ $3 ++ "\tDIV\t" ++ "\n"
  ++ "\tSWAP\t" ++ "\n"
  ++ $1 ++ "\tSWAP\t" ++ "\n" 
  ++ "\tSUB\t" ++ "\n"
}

{

{-
 Un type "stupide" -- ParseResult String est un synonyme de String.
    On a envie de remplacer "ParseResult a" par "a" directement,
    mais nous l'étendrons par la suite (questions 12 et suivantes)
-}
  
type ParseResult a = a

parseProgram :: String -> ParseResult String
parseProgram = parse . scanTokens

parseError :: [Token] -> ParseResult a
parseError [] = error "Parse error at the end of input"
parseError (h:_) = error $ "Parse error at line " ++ show (getTLine h) ++ ", column " ++ show (getTCol h) ++ ", on token " ++ show h
}


