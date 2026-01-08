%{
open Syntax
open Exp
module R = Cmd.Raw
%}

/* ── Tokens ─────────────────────────────────────────────────────────── */
%token <int> INT
%token <string> ID
%token COLONEQ
%token READINT
%token IF THEN ELSE
%token WHILE DO
%token LT
%token PLUS MINUS STAR
%token LPAREN RPAREN
%token SEMI
%token SKIP
%token EOF

/* ── Precedence / Associativity ─────────────────────────────────────── */
%left LT
%left PLUS MINUS STAR

/* ── Entrypoints ────────────────────────────────────────────────────── */
%start <Cmd.t> prog 
%type  <Cmd.Raw.t> cmd  
%type  <Exp.t> expr

%%

/* ── Program ────────────────────────────────────────────────────────── */
prog:
  | c = cmd; EOF                { Cmd.label c }

/* ── Commands (Raw) ─────────────────────────────────────────────────── */
cmd:
  | SKIP                        { R.Skip } 
  | ID COLONEQ expr             { R.RAssign ($1, $3) }
  | cmd SEMI cmd                { R.RSeq ($1, $3) }
  | IF expr THEN cmd ELSE cmd   { R.RCond ($2, $4, $6) }
  | WHILE expr DO cmd           { R.RWhile ($2, $4) }
  | LPAREN cmd RPAREN           { $2 }

/* ── Expressions ────────────────────────────────────────────────────── */
expr:
  | INT                         { Int $1 }
  | ID                          { Var $1 }
  | READINT                     { Read_int }
  | expr PLUS expr              { Bop (Plus,  $1, $3) }
  | expr MINUS expr             { Bop (Minus, $1, $3) }
  | expr STAR expr              { Bop (Times, $1, $3) }
  | expr LT expr                { Bop (Lt,    $1, $3) }
  | LPAREN expr RPAREN          { $2 }
