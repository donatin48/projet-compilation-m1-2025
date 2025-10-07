%{ (* -*- tuareg -*- *)

  open HopixAST
  open Position


%}

%token EOF

%token<string> STRING
%token<char> CHAR
%token<Int64.t> INT


%start<HopixAST.t> program

%%

program: ds=definition EOF
{
  ds
}

definition:
{
  []
}


%inline located(X): x=X {
  Position.with_poss $startpos $endpos x
}
