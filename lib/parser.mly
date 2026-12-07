(* The grammar of L2. Menhir reads this file and generates the parser. *)

%{
  open Ast
%}

(* tokens that carry a value, like the number or the variable name *)
%token <int> INT
%token <string> ID

%token TRUE FALSE
%token LET IN
%token IF THEN ELSE
%token WHILE DO
%token NEW
%token NOT
%token INT_TYPE BOOL_TYPE UNIT_TYPE REF_TYPE

%token ASSIGN
%token BANG
%token SEMI
%token COLON
%token LPAREN RPAREN
%token LBRACE RBRACE

%token OR AND
%token EQ LT GT
%token PLUS MINUS
%token TIMES DIV

%token EOF

%start <ast> program

%%

(* Each rule is one precedence level and only calls the level below it.
   The lower in the file, the stronger the operator binds. *)

program:
  | e = expr EOF { e }

(* expr is on the right, so a; b; c turns into a; (b; c) *)
expr:
  | a = asg SEMI b = expr     { Seq (a, b) }
  | e = asg                   { e }

(* you can only assign to a variable name, so 1 := 2 fails here.
   asg is on the right, so x := y := 1 turns into x := (y := 1) *)
asg:
  | x = ID ASSIGN e = asg     { Asg (x, e) }
  | e = alloc                 { e }

(* new takes everything on its right, so new 1 + 2 is new (1 + 2) *)
alloc:
  | NEW e = alloc             { New e }
  | e = or_                   { e }

(* the rule calls itself on the left, so 8 / 4 / 2 is (8 / 4) / 2 *)
or_:
  | a = or_ OR b = and_       { Binop (Or, a, b) }
  | e = and_                  { e }

and_:
  | a = and_ AND b = neg      { Binop (And, a, b) }
  | e = neg                   { e }

(* not sits above the comparisons, so not 1 < 2 is not (1 < 2) *)
neg:
  | NOT e = neg               { Not e }
  | e = cmp                   { e }

(* sum on both sides, so 1 < 2 < 3 is not accepted *)
cmp:
  | a = sum EQ b = sum        { Binop (Eq, a, b) }
  | a = sum LT b = sum        { Binop (Lt, a, b) }
  | a = sum GT b = sum        { Binop (Gt, a, b) }
  | e = sum                   { e }

sum:
  | a = sum PLUS b = prod     { Binop (Sum, a, b) }
  | a = sum MINUS b = prod    { Binop (Sub, a, b) }
  | e = prod                  { e }

prod:
  | a = prod TIMES b = unary  { Binop (Mul, a, b) }
  | a = prod DIV b = unary    { Binop (Div, a, b) }
  | e = unary                 { e }

(* calls itself so that !!r works; !(new 1) needs the parentheses *)
unary:
  | BANG e = unary            { Deref e }
  (* n is in Z, so -1 is a number; 1 - -1 is 1 minus -1 *)
  | MINUS n = INT             { Num (-n) }
  | e = atom                  { e }

(* let, if and while always end with }, so we can treat them like
   numbers and names without any ambiguity *)
atom:
  | n = INT                   { Num n }
  | TRUE                      { Bool true }
  | FALSE                     { Bool false }
  | x = ID                    { Id x }
  | LPAREN RPAREN             { Unit }
  | LPAREN e = expr RPAREN    { e }
  | LET x = ID COLON t = tp EQ e1 = expr IN LBRACE e2 = expr RBRACE
                              { Let (x, t, e1, e2) }
  | IF c = expr THEN LBRACE e1 = expr RBRACE ELSE LBRACE e2 = expr RBRACE
                              { If (c, e1, e2) }
  | WHILE c = expr DO LBRACE e = expr RBRACE
                              { Whi (c, e) }

(* ref ref int is ref (ref int) *)
tp:
  | INT_TYPE                  { TInt }
  | BOOL_TYPE                 { TBool }
  | UNIT_TYPE                 { TUnit }
  | REF_TYPE t = tp           { TRef t }
  | LPAREN t = tp RPAREN      { t }
