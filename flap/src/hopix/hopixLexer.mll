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

  let decode_char lexeme =
    let len = String.length lexeme in
    if len < 3 then invalid_arg "decode_char";
    let body = String.sub lexeme 1 (len - 2) in
    match body with
    | "\\n" -> '\n'
    | "\\t" -> '\t'
    | "\\r" -> '\r'
    | "\\b" -> '\b'
    | "\\'" -> '\''
    | "\\\\" -> '\\'
    | _ when String.length body = 1 -> body.[0]
    | _ when String.length body >= 2 && body.[0] = '\\' ->
        let rest = String.sub body 1 (String.length body - 1) in
        let digits =
          if rest = "" then invalid_arg "decode_char"
          else if rest.[0] = 'x' || rest.[0] = 'X'
          then "0x" ^ String.sub rest 1 (String.length rest - 1)
          else rest
        in
        let value =
          try int_of_string digits with Failure _ -> invalid_arg "decode_char"
        in
        if value < 0 || value > 255 then invalid_arg "decode_char";
        Char.chr value
    | _ -> invalid_arg "decode_char"

  let string_buffer = Buffer.create 13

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
  | '\'' atom '\'' as char { 
    try CHAR (decode_char char) with 
      _ -> error lexbuf "invalid character literal"
  }
  | '"' {
      string lexbuf
  }

  | eof             { EOF }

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

and string = parse
  | "\\n" { Buffer.add_char string_buffer '\n'; string lexbuf }
  | "\\t" { Buffer.add_char string_buffer '\t'; string lexbuf }
  | "\\b" { Buffer.add_char string_buffer '\b'; string lexbuf }
  | "\\r" { Buffer.add_char string_buffer '\r'; string lexbuf }
  | "\\\\" { Buffer.add_char string_buffer '\\'; string lexbuf }
  | "\\\"" { Buffer.add_char string_buffer '"'; string lexbuf }
  | "\\'" { Buffer.add_char string_buffer '\''; string lexbuf }
  | "\\" (digit digit digit as i) {
    let c = int_of_string i in
    if c < 0 || c > 255 then error lexbuf "invalid string literal";
    Buffer.add_char string_buffer (char_of_int c);
    string lexbuf
  }
  | "\\0" ("x" | "X") (hex hex as i) {
    let c = int_of_string ("0x" ^ i) in
    if c < 0 || c > 255 then error lexbuf "invalid string literal";
    Buffer.add_char string_buffer (char_of_int c);
    string lexbuf
  }
  | "\\0" ("b" | "B") (bin+ as i) {
    let c = int_of_string ("0b" ^ i) in
    if c < 0 || c > 255 then error lexbuf "invalid string literal";
    Buffer.add_char string_buffer (char_of_int c);
    string lexbuf
  }
  | "\\" (_ as c) {
    error lexbuf (Printf.sprintf "Bad escape sequence in string \\%c" c)
  }
  | '"' {
    let s = Buffer.contents string_buffer in
    Buffer.clear string_buffer;
    STRING s
  }
  | _ as c {
    Buffer.add_char string_buffer c;
    string lexbuf
  }
  | eof {
    error lexbuf "Unterminated string."
  }

