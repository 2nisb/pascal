{
module PascalParser(parseProgram,ParseResult,initEtat)

where

import Control.Monad.State.Lazy
import PascaLex

}

%name parse
%tokentype { Token }
%error { parseError }
%monad {ParseResult}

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
  while {TK _ WHILE}
  int {TK _ TYPE_INT}
  bool {TK _ TYPE_BOOL}
  true {TK _ TRUE}
  false {TK _ FALSE}
  '[' {TK _ LBRAK}
  ']' {TK _ RBRAK}
  ',' {TK _ COMMA}
  list {TK _ TYPE_LIST}
  '==' {TK _ TEST_EQU}
  '!=' {TK _ TEST_NON_EQU}
  '<' {TK _ TEST_LOWER}
  '>' {TK _ TEST_GREATER}

%left '+' '-'
%left '*' '/'
%left '%'
%left '(' ')'
%left '{' '}'
%%
  
Program : Linst { $1 ++ "\tSTOP\n" }

Linst : Inst { $1 }
  | Linst Inst { $1 ++ $2 }

Inst : Print ';' { $1 }
  | ';' { "" }
  | Com {$1}
  | Declare ';' {$1}
  | Affect ';' {$1}
  | Ask ';' {$1}
  | '{' Linst '}' {$2}
  | IfThenElse ';' {$1}
  | While ';' {$1}

Com : com {""}

Print : print Expr { ";/ print...\n" ++ $2 ++ "\tOUT\n" }

Declare : int var '=' Expr {
  $2 ++ "\tDS\t" ++ "\t1\n" 
  ++ "\tPUSH\t" ++ $2 ++ "\n" 
  ++ $4 ++ "\tSTORE\t" ++ "\n"
  }
  | bool var '=' Expr {
  $2 ++ "\tDS\t" ++ "\t1\n" 
  ++ "\tPUSH\t" ++ $2 ++ "\n" 
  ++ $4 ++ "\tSTORE\t" ++ "\n"
  }
  | list '(' integer ')' var {
  $5 ++ "\tDS\t\t" ++ show($3) ++ "\n"
  }


Affect : 
  var '[' Expr ']' '=' Expr {
  "\tPUSH\t" ++ $1 ++ "\n" 
  ++ $3 ++ "\tADD\t" ++ "\n"
  ++ $6 ++ "\tSTORE\t" ++ "\n"}
  | var '=' Expr {
  "\tPUSH\t" ++ $1 ++ "\n" 
  ++ $3 ++ "\tSTORE\t" ++ "\n"
  }

Ask : ask var {
  $2 ++ "\tDS\t" ++ "\t1\n" 
  ++ "\tPUSH\t" ++ $2 ++ "\n" 
  ++ "\tIN\n" ++ "\tSTORE\t" ++ "\n"
  }

IfThenElse : if Expr then Inst else Inst {% mkIf $2 $4 $6}

While : while Expr Inst {% mkWhile $2 $3}

Bool : true {"\tPUSH\t" ++ "1" ++ "\n" }
| false {"\tPUSH\t" ++ "0" ++ "\n" }

Expr : integer { "\tPUSH\t" ++ (show $1) ++ "\n" }
  | Bool {$1}
  | Expr '+' Expr {% mkArith PLUS $1 $3}
  | Expr '-' Expr {% mkArith MINUS $1 $3}
  | Expr '*' Expr {% mkArith MULT $1 $3}
  | Expr '/' Expr {% mkArith DIV $1 $3}
  | '(' Expr ')' {$2}
  | '-' Expr {
    "\tPUSH\t" ++ "0" ++ "\n" 
    ++ $2 ++ "\tSUB\t" ++ "\n"
  }
  | var {
    "\tPUSH\t" ++ $1 ++ "\n" 
    ++ "\tLOAD\t" ++ "\n"
    }
  | Expr '%' Expr {$1 ++ $3 ++ "\tDIV\t" ++ "\n" ++
    $3 ++ "\tMUL\t" ++ "\n" ++
    $1 ++ "\tSWAP\t" ++ "\n" ++
    "\tSUB\t" ++ "\n"
    } 
  | var '[' Expr ']' {
    "\tPUSH\t" ++ $1 ++ "\n"
    ++ $3 ++ "\tADD\t" ++ "\n"
    ++ "\tLOAD\t" ++ "\n"}
  | Test {$1}

Test : Expr '==' Expr {% mkTestEqu $1 $3}
Test : Expr '!=' Expr {% mkTestNonEqu $1 $3}
Test : Expr '<' Expr {% mkTestLower $1 $3}
Test : Expr '>' Expr {% mkTestGreater $1 $3}

{
data Etat = Etat {counter :: Integer} deriving (Eq, Show)

type ParseResult a = State Etat a

instrOfTok :: TokenName -> String
instrOfTok (PLUS) = "ADD"
instrOfTok (MINUS) = "SUB"
instrOfTok (MULT) = "MUL"
instrOfTok (DIV) = "DIV"
instrOfTok _ = error "AST error"
mkArith :: TokenName -> String -> String -> ParseResult String
mkArith tok l r =  do
  s <- get
  let name = "foo" ++ show (counter s)
      s' = incrCounter s
  put s'
  return (name ++ "\tDS\t1\n" ++
           "\tPUSH\t" ++ name ++ "\n" ++ r ++ "\tSTORE\n" ++
           l ++
           "\tPUSH\t" ++ name ++ "\n" ++ "\tLOAD\n" ++
           "\t" ++ (instrOfTok tok) ++ "\n")

mkIf :: String -> String -> String -> ParseResult String
mkIf cond inst_then inst_else = do
  s <- get 
  let labelse = "labelse" ++ show (counter s)
      s1 = incrCounter s
      labfin = "labfin" ++ show (counter s1)
      s2 = incrCounter s1
  put s2
  return (cond ++ "\n" 
    ++ "\tBEZ\t" ++ labelse ++ "\n" 
    ++ inst_then ++ "\n" 
    ++ "\tPUSH\t" ++ labfin ++ "\n"
    ++ "\tGOTO\t" ++ "\n"
    ++ labelse ++ "\tEQU *\t" ++ "\n"
    ++ inst_else ++ "\n"
    ++ labfin ++ "\tEQU *\t" ++ "\n"
    )

mkWhile :: String -> String -> ParseResult String
mkWhile cond inst_while = do
  s <- get 
  let labdebut = "labdebut" ++ show (counter s)
      s1 = incrCounter s
      labfin = "labfin" ++ show (counter s1)
      s2 = incrCounter s1
  put s2
  return (labdebut ++ "\tEQU *\t" ++ "\n"
    ++ cond
    ++ "\tBEZ\t\t" ++ labfin ++ "\n"
    ++ inst_while  
    ++ "\tPUSH\t" ++ labdebut ++ "\n"
    ++ "\tGOTO\t" ++ "\n"
    ++ labfin ++ "\tEQU *\t" ++ "\n"
    )
    
mkTestEqu :: String -> String -> ParseResult String
mkTestEqu l r = do
  s <- get 
  let labvrai = "labvrai" ++ show (counter s)
      s1 = incrCounter s
      labfin = "labfin" ++ show (counter s1)
      s2 = incrCounter s1
  put s2
  return (l ++ r ++ "\tSUB\t" ++ "\n" 
    ++ "\tBEZ\t" ++ labvrai ++ "\n" 
    ++ "\tPUSH\t" ++ "0" ++ "\n"
    ++ "\tPUSH\t" ++ labfin ++ "\n"
    ++ "\tGOTO\t" ++ "\n"
    ++ labvrai ++ "\tEQU *\t" ++ "\n"
    ++ "\tPUSH\t" ++ "1" ++ "\n"
    ++ labfin ++ "\tEQU *\t" ++ "\n"
    )

mkTestNonEqu :: String -> String -> ParseResult String
mkTestNonEqu l r = do
  s <- get 
  let labvrai = "labvrai" ++ show (counter s)
      s1 = incrCounter s
      labfin = "labfin" ++ show (counter s1)
      s2 = incrCounter s1
  put s2
  return (l ++ r ++ "\tSUB\t" ++ "\n" 
    ++ "\tBEZ\t" ++ labvrai ++ "\n" 
    ++ "\tPUSH\t" ++ "1" ++ "\n"
    ++ "\tPUSH\t" ++ labfin ++ "\n"
    ++ "\tGOTO\t" ++ "\n"
    ++ labvrai ++ "\tEQU *\t" ++ "\n"
    ++ "\tPUSH\t" ++ "0" ++ "\n"
    ++ labfin ++ "\tEQU *\t" ++ "\n"
    )

mkTestGreater :: String -> String -> ParseResult String
mkTestGreater l r = do
  s <- get 
  let labvrai = "labvrai" ++ show (counter s)
      s1 = incrCounter s
      labfin = "labfin" ++ show (counter s1)
      s2 = incrCounter s1
  put s2
  return (l ++ r ++ "\tSUB\t" ++ "\n" 
    ++ "\tBGZ\t" ++ labvrai ++ "\n" 
    ++ "\tPUSH\t" ++ "0" ++ "\n"
    ++ "\tPUSH\t" ++ labfin ++ "\n"
    ++ "\tGOTO\t" ++ "\n"
    ++ labvrai ++ "\tEQU *\t" ++ "\n"
    ++ "\tPUSH\t" ++ "1" ++ "\n"
    ++ labfin ++ "\tEQU *\t" ++ "\n"
    )

mkTestLower :: String -> String -> ParseResult String
mkTestLower l r = do
  s <- get 
  let labvrai = "labvrai" ++ show (counter s)
      s1 = incrCounter s
      labfin = "labfin" ++ show (counter s1)
      s2 = incrCounter s1
  put s2
  return (l ++ r ++ "\tSUB\t" ++ "\n" 
    ++ "\tBGZ\t" ++ labvrai ++ "\n" 
    ++ "\tPUSH\t" ++ "1" ++ "\n"
    ++ "\tPUSH\t" ++ labfin ++ "\n"
    ++ "\tGOTO\t" ++ "\n"
    ++ labvrai ++ "\tEQU *\t" ++ "\n"
    ++ "\tPUSH\t" ++ "0" ++ "\n"
    ++ labfin ++ "\tEQU *\t" ++ "\n"
    )

incrCounter :: Etat -> Etat
incrCounter s = Etat {counter = (counter s) + 1}
initEtat :: Etat
initEtat = Etat 42

parseProgram :: String -> ParseResult String
parseProgram = parse . scanTokens

parseError :: [Token] -> ParseResult a
parseError [] = error "Parse error at the end of input"
parseError (h:_) = let p = getTPosn h in error $ "Parse error at line " ++ show (getALine p) ++ ", column " ++ show (getACol p) ++ ", on token " ++ show h
}
