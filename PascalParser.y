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
  print {TK_PRINT _}
  ';' {TK_SEP _}
  integer {TK_INT _ $$}
  var {TK_VAR $$}
  ask {TK_ASK _}
  '+' {TK_ADD _}
  '-' {TK_SUB _}
  '*' {TK_MULT _}
  '/' {TK_DIV _}
  '(' {TK_LPAR _}
  ')' {TK_RPAR _}
  '{' {TK_LBRAC _}
  '}' {TK_RBRAC _}
  '=' {TK_EQU _}
  com {TK_COM _}
  if {TK_IF _}
  then {TK_THEN _}
  else {TK_ELSE _}
  '%' {TK_MOD _}



%left '+' '-'
%left '*' '/'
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
  | Ask ';' {$1}
  | '{' Linst '}' {$2}
  | IfThenElse ';' {$1}

Com : com {""}

Print : print Expr { ";/ print...\n" ++ $2 ++ "\tOUT\n" }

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

Expr : integer { "\tPUSH\t" ++ (show $1) ++ "\n" }
  | Expr '+' Expr {% mkArith $2 $1 $3}
  | Expr '-' Expr {% mkArith $2 $1 $3}
  | Expr '*' Expr {% mkArith $2 $1 $3}
  | Expr '/' Expr {% mkArith $2 $1 $3}
  | '(' Expr ')' {$2}
  | '-' Expr {
    "\tPUSH\t" ++ "0" ++ "\n" 
    ++ $2 ++ "\tSUB\t" ++ "\n"
  }
  | var {
  "\tPUSH\t" ++ $1 ++ "\n" 
  ++ "\tLOAD\t" ++ "\n"
  }
  | Expr '%' Expr {% modulo $1 $3} 
{
  
data Etat = Etat {counter :: Integer} deriving (Eq, Show)

type ParseResult a = State Etat a

instrOfTok :: Token -> String
instrOfTok (TK_ADD _) = "ADD"
instrOfTok (TK_SUB _) = "SUB"
instrOfTok (TK_MULT _) = "MUL"
instrOfTok (TK_DIV _) = "DIV"
instrOfTok _ = error "AST error"
mkArith :: Token -> String -> String -> ParseResult String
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
modulo :: String -> String -> ParseResult String
modulo l r = do
  s <- get
  let name = "foo" ++ show (counter s)
      s' = incrCounter s
  put s' 
  mkArith TK_DIV l r


incrCounter :: Etat -> Etat
incrCounter s = Etat {counter = (counter s) + 1}
initEtat :: Etat
initEtat = Etat 42

parseProgram :: String -> ParseResult String
parseProgram = parse . scanTokens

parseError :: [Token] -> ParseResult a
parseError [] = error "Parse error at the end of input"
parseError (h:_) = let p = getAPosn h in error $ "Parse error at line " ++ show (getALine p) ++ ", column " ++ show (getACol p) ++ ", on token " ++ show h
}
