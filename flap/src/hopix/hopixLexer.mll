{ (* -*- tuareg -*- *)
  open Lexing
  open Error
  open Position
  open HopixParser

  let next_line_and f lexbuf  =
    Lexing.new_line lexbuf;
    f lexbuf

  let error lexbuf =
    error "lexing" (lex_join lexbuf.lex_start_p lexbuf.lex_curr_p)


}

let newline = ('\010' | '\013' | "\013\010")

let blank   = [' ' '\009' '\012']

let digit = ['0'-'9']

let alpha = ['a'-'z']
let alpha_maj = ['A'-'Z']
let alpha_num = alpha | alpha_maj | digit | '_'


let decimal = '-'? digit+
let hex = ['0'-'9' 'a'-'f' 'A'-'F']
let bin = ['0'-'1']
let oct = ['0'-'7']

let atom = 
   '\\' ['0'-'2'] ['0'-'5'] ['0'-'5']                (* \000 ... \255 *)
  | "\\0x" hex hex                                   (* \0x[0-9a-fA-F]² *)
  | [' '-'~'] # [''']                                (* printable - ' *)
  | "\\\\" | "\\'" | "\\n" | "\\t" | "\\b" | "\\r"   (*  \\ | \' | \n | \t | \b | \r *)


rule token = parse
  (** Layout *)
  | newline         { next_line_and token lexbuf }
  | blank+          { token lexbuf               }
  | "##"            { commentline lexbuf }
  | "(*"            { comment 1 lexbuf }
  | "*)"            { error lexbuf "comment not started" }

  (** Keywords *)
  | "val"           { VAL  }
  | "type"          { TYPE }
  | "let"           { LET }
  | "if"            { IF }
  (* | "fi"            { FI } *)
  | "while"         { WHILE }
  | "then"          { THEN }
  | "else"          { ELSE }
  | "and"           { AND }
  (* | "or"            { OR } *)
  | "extern"        { EXTERN }
  | "fun"           { FUN }
  | "match"         { MATCH }
  | "do"            { DO }
  | "until"         { UNTIL }
  | "from"          { FROM }
  | "to"            { TO }
  | "ref"           { REF }
  | "in"            { IN }
  | "for"           { FOR }
  | "{"             { LBRACE }
  | "}"             { RBRACE }
  | "["             { LBRACKET }
  | "]"             { RBRACKET }
  | "("             { LPAREN }
  | ")"             { RPAREN }
  | "_"             { WILDCARD }
  | "\\"            { BACKSLASH }

  (* unops *)
  | "!"             { EXCLAMATION }

  (* binops  *)
  | "+"             { PLUS }
  | "-"             { MINUS }
  | "*"             { STAR }
  | "/"             { SLASH }
  | "=?"            { EQ }
  | "="             { EQUAL }
  | "&&"            { LAND }
  | "&"             { SOLO_AND }
  | "||"            { LOR }
  | "|"             { PIPE }
  | "<=?"           { LTE }
  | ">=?"           { GTE }
  | "<?"            { LT }
  | ">?"            { GT }
  | ":="            { REF_EQ }
  | "->"            { RARROW }
  | "<"             { CHEVRON_INF }
  | ">"             { CHEVRON_SUP }
  | ":"             { COLON }
  | "."             { DOT }
  | ","             { COMMA }
  | ";"             { SEMICOLON }


  | alpha alpha_num* as var_id { ID(var_id) }                               (*variable, type ou label*)
  | alpha_maj alpha_num* as constr_id { CONSTR_ID(constr_id) }              (*constructeur *)
  | '`' alpha alpha_num* as type_variable { TYPE_ID(type_variable) }        (*variable quote *)
  | decimal | "0x" hex+ | "0b" bin+ | "0o" oct+ as int_lit {
    try INT(Int64.of_string(int_lit)) with
      _ -> error lexbuf "Integer literal too large."
    }  
  | '\'' atom '\'' as char { CHAR(char.[1] ) }                              (*char entre ' ' *)
  | "\"" (atom | ''' | "\\\"")* "\"" as string { STRING(string) }           (*string*)

  | eof             { EOF       }

  (** Lexing error. *)
  | _               { error lexbuf "unexpected character." }

and comment level = parse
  | "*)" {
    if level = 1 then
      (* Printf.printf "comment closed\n%!"; *)
      token lexbuf
    else
      (* Printf.printf "comment nested\n%!"; *)
      comment (pred level) lexbuf
  }
  | "(*" {
    comment (succ level) lexbuf
  }
  | eof {
    error lexbuf "unterminated comment."
  }
  | newline {
    next_line_and (comment level) lexbuf
  }
  | _ {
    comment level lexbuf
  }

and commentline = parse
  | newline { next_line_and token lexbuf }
  | eof { EOF }
  | _ { commentline lexbuf }

