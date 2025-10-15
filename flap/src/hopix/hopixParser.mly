%{ (* -*- tuareg -*- *)

  open HopixAST
  open Position


%}

%token VAL
%token PLUS MINUS STAR SLASH
%token FUN WHILE
%token LTE LT GT GTE EQUAL EQ REF_EQ EXCLAMATION
%token IF THEN ELSE MATCH DO UNTIL FROM FOR (*FI*) 
%token AND OR EXTERN IN PIPE SOLO_AND
%token LBRACKET RBRACKET COMMA BACKSLASH RARROW UNDERSCORE (*UNIT *)
%token LBRACE RBRACE COLON
%token CHEVRON_INF CHEVRON_SUP DOT
%token<string> STRING
%token<char> CHAR
%token LPAREN RPAREN
%token REF
%token SEMICOLON EOF
%token LET TYPE
%token<Int64.t> INT
%token<string> ID CONSTR_ID TYPE_ID


%right SEMICOLON
%nonassoc FUN AND ELSE
%nonassoc DEQUAL
%nonassoc DRARROW
%left LOR
%left LAND
%nonassoc LTE LT GT GTE EQ
%left INFIXID
%left PLUS MINUS
%left STAR SLASH


%start<HopixAST.t> program

%%

program: ds=list(located(definition)) EOF
{
   ds
}

definition:
TYPE type_con=TYPE_ID  {
  []
}
| EXTERN var_id=ID {
  []
}
| def=vdefinition{
  def
}

tdefinition:
{
  []
}

vdefinition:
LET var_id=ID t= option(type_scheme)  EQ expr=expression {
  []
}
| FUN body=fundef  body_list=fundef_list {
  []
}

fundef_list:
| AND body=fundef rest=fundef_list {
  body :: rest
}
| {
  []
}


fundef:
{
  []
}

type_:
{
  []
}

type_scheme:
{
  []
}


expression:
{
  []
}

binop:
| PLUS    { }
| MINUS   { }
| STAR    { }
| SLASH   { }
| AND     { }
| OR      { }
| EQ      { }
| LTE     { }
| GTE     { }
| LT      { }
| GT      { } 

branches:
{
  []
}

branch:
{
  []
}

pattern:
{
  []
}


%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}
