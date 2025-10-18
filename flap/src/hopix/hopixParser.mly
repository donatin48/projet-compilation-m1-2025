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
%token LBRACKET RBRACKET COMMA BACKSLASH RARROW WILDCARD (*UNIT *)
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

program: ds=list(located(definition)) EOF {
   ds
}

definition:
TYPE type_con=located(type_constructor) ty_var_seq=angle_type_var_sequence tdef=option(tdefinition_opt) {
  DefineType (type_con, ty_var_seq, match tdef with Some t -> t | None -> Abstract)
}
| EXTERN var_id=located(identifier) COLON ty_sh=located(type_scheme) {
  DeclareExtern (var_id, ty_sh)
}
| vdef=vdefinition{
  DefineValue (vdef)
}

(* < type_variable { , type_variable } > *)
angle_type_var_sequence:
CHEVRON_INF ty_var_seq=separated_nonempty_list(COMMA, located(type_variable)) CHEVRON_SUP { 
  ty_var_seq 
}
| { [] }

(* = tdefinition *)
tdefinition_opt:
EQUAL tdef=tdefinition { 
  tdef 
}

tdefinition:
option(PIPE) constr_id=located(constructor) ty_seq=paren_ty_sequence rest=list(type_somme_sequence) {
  DefineSumType ((constr_id, ty_seq)::rest)
}
| LBRACE pair_label_ty=pair_label_type rest=separated_list(COMMA,pair_label_type) RBRACE {
  DefineRecordType (pair_label_ty::rest)
}
| { 
  Abstract 
}

(* ( type { , type } ) *)
paren_ty_sequence:
LPAREN ty_seq=separated_nonempty_list(COMMA, located(ty)) RPAREN { 
  ty_seq 
}
| { [] }

(* | constr_id [ ( type { , type }) ] *)
type_somme_sequence:
PIPE constr_id=located(constructor) ty_seq=paren_ty_sequence {
  (constr_id, ty_seq)
}


(* label_id : type *)
pair_label_type:
label_id=located(label) COLON ty=located(ty){
  (label_id,ty)
}

vdefinition:
LET var_id=located(identifier) ty_sh=option(type_scheme_opt) EQUAL expr=located(expression) {
  SimpleValue ((var_id, ty_sh, expr))
}
| FUN body=fundef  body_list=separated_list(AND,fundef) {
  RecFunctions (body::body_list)
}

(* : type_scheme *)
type_scheme_opt:
COLON ty_sh=located(type_scheme) { 
  ty_sh 
}


fundef:
ty_sh=option(type_scheme_opt) var_id=located(identifier) p=located(pattern) EQUAL expr=located(expression) {
  (var_id, ty_sh, FunctionDefinition (p,expr))
}

ty:
type_con=type_constructor ty_seq=angle_ty_sequence { 
  TyCon (type_con, ty_seq) 
}
| t1=located(ty) RARROW t2=located(ty) { 
  TyArrow (t1, t2) 
}
| t1=located(ty) STAR t2=located(ty) rest=separated_list(STAR, located(ty)) { 
  TyTuple (t1 :: t2 :: rest) 
}
| type_var=type_variable { 
  TyVar (type_var) 
}
| LPAREN t=ty RPAREN { 
  t 
}


(* < type { , type } > *)
angle_ty_sequence:
CHEVRON_INF ty_seq=separated_nonempty_list(COMMA, located(ty)) CHEVRON_SUP { 
  ty_seq 
}
| { [] }

type_scheme:
ty_var_seq=bracket_type_var_sequence t=located(ty) {
  ForallTy (ty_var_seq, t)
}

(* [ type_variable { , type_variable } ]*)
bracket_type_var_sequence:
LBRACKET ty_var_seq=separated_nonempty_list(COMMA, located(type_variable)) RBRACKET { 
  ty_var_seq 
}
| { [] }


expression:
| se= simple_expression{
  se
}
// | e1=located(expression) op=located(binop) e2=located(expression){
//   Apply(Apply(Position.with_poss op.position (Variable(op, None)), e1), e2)
// }
| e1=located(expression) e2=located(expression){
   Apply(e1,e2) 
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
| MATCH LPAREN e1=located(expression) RPAREN LBRACE e2=branches RBRACE {
  Case(e1,e2)
}
| DO LBRACE e1=located(expression) RBRACE UNTIL LPAREN e2=located(expression) RPAREN {
  Sequence([e1; Position.with_poss $startpos $endpos (While(e2,e1))])
}
| FOR id=located(identifier) FROM LPAREN e1=located(expression) RPAREN TO LPAREN e2=located(expression)
    RPAREN LBRACE e3=located(expression) RBRACE {
      For(id,e1,e2,e3)
    }
| e1=located(expression) SEMICOLON e2=located(expression){
  Sequence([e1;e2]) 
}
| vd=vdefinition SEMICOLON e1=located(expression){
  Define(vd, e1)
}
| BACKSLASH p=located(pattern) RARROW e=located(expression){
  Fun(FunctionDefinition(p,e))
}
| e=located(expression) DOT label_id=located(label) ty_seq=option(angle_ty_sequence_opt) {
  Field(e, label_id, ty_seq)
}
| e1=located(expression) e2=located(expression){
  Apply(e1,e2)
}
| var_id=located(identifier) types=option(angle_ty_sequence_opt) {
  Variable(var_id, types)
}
| IF LPAREN e1=located(expression) RPAREN THEN LBRACE e2=located(expression) RBRACE ELSE LBRACE e3=located(expression) RBRACE {
  IfThenElse(e1,e2,e3)
}
| IF LPAREN e1=located(expression) RPAREN THEN LBRACE e2=located(expression) RBRACE {
  IfThenElse(e1,e2,Position.unknown_pos (Tuple []))
}
| constr_id=located(constructor) ty_seq=option(angle_ty_sequence_opt) expr_seq=paren_expression_sequence {
  Tagged(constr_id, ty_seq, expr_seq)
}
| LPAREN expr=expression RPAREN {
  expr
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
| LPAREN e1=located(expression) COMMA e2=located(expression) rest=tuple_rest RPAREN {
  Tuple (e1 :: e2 :: rest)
}
| LPAREN e=located(expression) COLON t=located(ty) RPAREN {
  TypeAnnotation(e,t)
}
| LBRACE first_pair=pair_label_expression rest_pairs=record_rest RBRACE ty_seq=option(angle_ty_sequence_opt) {
  Record (first_pair :: rest_pairs, ty_seq)
}
| LPAREN RPAREN {
  Tuple([])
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

binop:
| PLUS      { Id "+" }
| MINUS     { Id "-" }
| STAR      { Id "*" }
| SLASH     { Id "/" }
| LAND      { Id "&&" }
| LOR       { Id "||" }
| EQ        { Id "=?" }
| LTE       { Id "<=?" }
| GTE       { Id ">=?" }
| LT        { Id "<?" }
| GT        { Id ">?" }

branches:
| option(PIPE) first_branch=located(branch) rest_branches=branch_rest {
  first_branch :: rest_branches
}
| {
  []
}

(* { | branch} *)
branch_rest:
| PIPE b=located(branch) rest=branch_rest {
  b :: rest 
}
| { [] }

(* { , expr } *)
tuple_rest:
| COMMA e=located(expression) rest=tuple_rest {
  e :: rest
}
| { [] }

(* { , label_id = expr } *)
record_rest:
| COMMA pair=pair_label_expression rest=record_rest {
  pair :: rest
}
| { [] }

(* label_id = expr *)
pair_label_expression:
| label_id=located(label) EQUAL expr=located(expression) {
  (label_id, expr)
}

branch:
| pattern=located(pattern) RARROW expr=located(expression) {
  Branch(pattern, expr)
}

pattern:
var_id=located(identifier) {
  PVariable (var_id)
}
| WILDCARD {
  PWildcard
}
| p=located(pattern) COLON t=located(ty) {
  PTypeAnnotation (p, t)
}
| l=located(literal) {
  PLiteral (l)
}
| constr_id=located(constructor) ty_seq=option(angle_ty_sequence_opt) p_seq=paren_pattern_sequence {
  PTaggedValue (constr_id, ty_seq, p_seq)
}
| LBRACE pair_label_pat=pair_label_pattern rest=separated_list(COMMA, pair_label_pattern) RBRACE ty_seq=option(angle_ty_sequence_opt) {
  PRecord (pair_label_pat :: rest, ty_seq)
}
| LPAREN p=separated_list(COMMA,located(pattern)) RPAREN {
  PTuple (p)
}
| p1=located(pattern) PIPE p2=located(pattern) rest=separated_list(PIPE, located(pattern)) { 
  POr (p1 :: p2 :: rest) 
}
| p1=located(pattern) SOLO_AND p2=located(pattern) rest=separated_list(SOLO_AND, located(pattern)) { 
  PAnd (p1 :: p2 :: rest) 
}

(* < [ type { , type } ] > *)
angle_ty_sequence_opt:
|CHEVRON_INF ty_seq=separated_list(COMMA,located(ty)) CHEVRON_SUP{
  ty_seq
}

(* ( pattern { , pattern } ) *)
paren_pattern_sequence:
LPAREN p_seq=separated_nonempty_list(COMMA, located(pattern)) RPAREN {
  p_seq
}
| { [] }

(* ( expr { , expr } ) *)
paren_expression_sequence:
LPAREN e_seq=separated_nonempty_list(COMMA, located(expression)) RPAREN {
  e_seq
}
| { [] }

(* label_id = pattern *)
pair_label_pattern:
label_id=located(label) EQUAL p=located(pattern) {
  (label_id, p)
}


identifier:
id=ID {
  Id (id)
}

type_constructor:
type_constr=ID {
  TCon (type_constr)
}

type_variable:
type_var=TYPE_ID {
  TId (type_var)
}

constructor:
constr_id=CONSTR_ID {
  KId (constr_id)
}

label:
label_id=ID {
  LId (label_id)
}


%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}
