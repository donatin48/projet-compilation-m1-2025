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

let atom = "" (* todo *)


rule token = parse
  (** Layout *)
  | newline         { next_line_and token lexbuf }
  | blank+          { token lexbuf               }

  (** Keywords *)
  | alpha alpha_num* as var_id {  }
  | alpha_maj alpha_num* as constr_id {  }
  | alpha alpha_num* as label_id {  }
  | alpha alpha_num* as type_con {  }
  | '`' alpha alpha_num* as type_variable {  }
  | decimal | "0x" hex+ | "0b" bin+ | "0o" oct+ as int_lit {  }
  | ''' atom ''' as char {  }
  | "\"" ((atom | ''' | "\"")   -"\"" )* "\"" as string {  }
  | atom as a {  }

  | eof             { EOF       }

  (** Lexing error. *)
  | _               { error lexbuf "unexpected character." }

