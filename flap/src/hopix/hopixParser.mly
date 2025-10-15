%{ (* -*- tuareg -*- *)

  open HopixAST
  open Position


%}

%token VAL
%token PLUS MINUS STAR SLASH
%token FUN WHILE TO
%token LTE LT GT GTE EQUAL EQ REF_EQ EXCLAMATION
%token IF THEN ELSE MATCH DO UNTIL FROM FOR (*FI*) 
%token LAND AND LOR EXTERN IN PIPE SOLO_AND 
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
%nonassoc RARROW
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
| se= simple_expression{
  se
}
| e1=located(expression) op=located(binop) e2=located(expression){
  (*Apply(Apply(ID(op),e1),e1) *) 
}
| e1=located(expression) e2=located(expression){
  (* Apply((e1,e2)) *) 
}
| REF e=located(expression) {
  Ref(e)
}
| EXCLAMATION e=located(expression) {
  Read(e)
}
| e1=located(expression) REF_EQ e2=located(expression) {
  Assign(e1,e2)
}
| WHILE LPAREN e1=located(expression) RPAREN LBRACE e2=located(expression) RBRACE {
  While(e1,e2)
}
| MATCH LPAREN e1=located(expression) RPAREN LBRACE e2=located(branch) RBRACE {
  Case(e1,e2)
}
| DO LBRACE e1=located(expression) RBRACE LPAREN e2=located(expression) RPAREN {
  Sequence( e1 :: While(e1,e2))
}
| FOR id=ID FROM LPAREN e1=located(expression) RPAREN TO LPAREN e2=located(expression)
    RPAREN LBRACE e3=located(expression) RBRACE {
      For(id,e1,e2,e3)
    }
| e1=located(expression) SEMICOLON e2=located(expression){
  Sequence(e1::e2) 
}
| vd=vdefinition SEMICOLON e1=expression{
  Define(vd,e1)
}
| BACKSLASH p=located(pattern) RARROW e=located(expression){
  Fun(FunctionDefinition(p,e))
}
| e1=expression e2=expression{
  Apply(e1,e2) 
}


simple_expression:
| vse=very_simple_expression{
  vse
}

very_simple_expression:
| l=located(literal){
  Literal l
}
| LPAREN e=expression RPAREN {
  e
}
| LPAREN e=located(expression) COLON t=located(type_) RPAREN {
  TypeAnnotation(e,t)
}
| l=literal{
  l
}

literal:
| x=INT {
  LInt x
}
| MINUS x=INT {
  LInt (Int64.neg x)
}
| s=STRING {
  LString s
}
| c=CHAR {
  LChar c
}
| LPAREN RPAREN{
  Tuple([])
}

binop:
| PLUS    {"+"}
| MINUS   {"-"}
| STAR    {"*"}
| SLASH   {"/"}
| LAND     {"&&"}
| LOR      {"||"}
| EQ      {""}
| LTE     {""}
| GTE     {""}
| LT      {""}
| GT      {""} 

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
