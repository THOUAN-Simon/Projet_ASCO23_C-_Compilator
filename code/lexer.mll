{
    open Parser

    (* Pour construire les chaînes de caractères *)
    let string_buffer = Buffer.create 256

    (* Lecture d'un entier *)
    let parse_int_const lexbuf s = 
        (* Gérer la présence de signe *)
        let sign, num = 
            if String.length s > 0 && (s.[0] = '+' || s.[0] = '-') then
                (String.sub s 0 1, String.sub s 1 (String.length s - 1))
            else
                ("", s)
        in
        try
            if String.length num > 2 && (num.[0] == '0' && (num.[1] = 'x' || num.[1] = 'X')) then
                (* Hexadécimal *)
                INT (int_of_string s)
            else if String.length num > 1 && num.[0] = '0' then
                (* Octal - vérifier que tous les chiffres sont valides (0-7) *)
                let octal_part = String.sub num 1 (String.length num - 1) in
                for i = 0 to String.length octal_part - 1 do
                    if octal_part.[i] < '0' || octal_part.[i] > '7' then
                        let pos = Lexing.lexeme_start_p lexbuf in
                        Printf.eprintf "Erreur de syntaxe: chiffre invalide '%c' dans le nombre octal %s à L%d:C%d\n"
                            octal_part.[i] s pos.Lexing.pos_lnum
                            (pos.Lexing.pos_cnum - pos.Lexing.pos_bol);
                        exit 1
                done;
                INT (int_of_string (sign ^ "0o" ^ octal_part)) (* Format d'un octal en OCaml *)
            else
                (* Décimal *)
                INT (int_of_string s)
        with Failure msg ->
            failwith ("Erreur de lecture du nombre " ^ s ^ ": " ^ msg)

    (* Lecture d'un flottant *)
    let parse_float_const s = 
        FLOAT (float_of_string s)
}

let digit = ['0'-'9']
let letter = ['a'-'z''A'-'Z']
let identifier = (letter | '_') (letter | digit | '_')* 
let whitespace = [' ''\t''\r']
let newline = '\n'

(* Règles *)
rule lex = parse
    (* Espaces / Nouvelle ligne *)
    | whitespace+           { lex lexbuf }
    | newline               { Lexing.new_line lexbuf; lex lexbuf }

    (* Commentaires *)
    | "//"                  { comment_line lexbuf }                 (* 'comment_line' définie ci-après *)
    | "/*"                  { comment_block lexbuf; lex lexbuf }    (* 'comment_block' définie ci-après *)

    (* Directives préprocesseurs *)
    | '#'[^'\n']*newline   { Lexing.new_line lexbuf; lex lexbuf }

    (* Mots clés *)
    | "void"        { VOID }
    | "char"        { CHAR_KW }
    | "int"         { INT_KW }
    | "float"       { FLOAT_KW }
    | "double"      { DOUBLE_KW }
    | "signed"      { SIGNED }
    | "unsigned"    { UNSIGNED }
    | "short"       { SHORT }
    | "long"        { LONG }
    | "if"          { IF }
    | "else"        { ELSE }
    | "while"       { WHILE }
    | "do"          { DO }
    | "for"         { FOR }
    | "return"      { RETURN }
    | "sizeof"      { SIZEOF }

    (* Délimiteurs/Opérateurs *)
    | '('   { LPAREN }
    | ')'   { RPAREN }
    | '{'   { LBRACE }
    | '}'   { RBRACE }
    | '['   { LBRACKET }
    | ']'   { RBRACKET }
    | ';'   { SEMICOLON }
    | ','   { COMMA }
    | '*'   { STAR }
    | '&'   { AMPERSAND }
    | '!'   { NOT }
    | '+'   { PLUS }
    | '-'   { MINUS }
    | '/'   { SLASH }
    | '%'   { PERCENT}
    | '='   { ASSIGN }
    | "+="  { PLUS_ASSIGN }
    | "-="  { MINUS_ASSIGN }
    | "*="  { STAR_ASSIGN }
    | "/="  { SLASH_ASSIGN }
    | "%="  { PERCENT_ASSIGN }
    | "=="  { EQ }
    | "!="  { NEQ }
    | "<"   { LT }
    | ">"   { GT }
    | "<="  { LTE }
    | ">="  { GTE }
    | "&&"  { AND }
    | "||"  { OR }

    (* Constantes - chaîne de caractère *)
    | '"'   { string_const lexbuf } (* 'string_const' définie ci-après *)

    (* Constantes - numérique *)
    | ['+''-']? ("0x" | "0X") (['0'-'9' 'a'-'f' 'A'-'F']+) (* entier en hexadécimal *)
        { parse_int_const lexbuf (Lexing.lexeme lexbuf) }
    | ['+''-']? '0' (['0'-'7']+) (* entier en octal *)
        { parse_int_const lexbuf (Lexing.lexeme lexbuf) }
    | ['+''-']? (digit+ | (digit + '.' digit*) | (digit*  '.' digit+)) (['e''E'] ['-''+']? digit+)? (* nombre décimal *)
        {
            let s = Lexing.lexeme lexbuf in
            if String.contains s '.' || String.contains s 'e' || String.contains s 'E' then (* flottant *)
                parse_float_const s
            else (* entier *)
                parse_int_const lexbuf s
        }

    (* Identifiants *)
    | identifier { IDENT (Lexing.lexeme lexbuf) }

    (* Fin *)
    | eof { EOF }

    (* Erreur *)
    |_ { failwith ("Caractère inatendu: " ^ Lexing.lexeme lexbuf) }

(* Commentaire sur une ligne *)
and comment_line = parse
    | newline   { Lexing.new_line lexbuf; lex lexbuf }  (* fin de la ligne -> on a fini *)
    | _         { comment_line lexbuf }                 (* n'importe quel caractère commenté -> on ignore *)
    | eof       { EOF }                                 (* fin du fichier -> on peut finir *)

(* Commentaire en bloc *)
and comment_block = parse
    | "*/"      { () }                                              (* fin du bloc -> on a fini *)
    | newline   { Lexing.new_line lexbuf; comment_block lexbuf }    (* fin de la ligne -> on continue de lire le bloc *)
    | _         { comment_block lexbuf }                            (* n'importe quel caractère commenté -> on ignire *)
    | eof       { failwith "Commentaire en bloc non terminé" }      (* fin du fichier -> erreur *)

(* Constantes - chaînes de caractères *)
and string_const = parse
    | '"'       { let s = Buffer.contents string_buffer in                  (* Fin de la chaine de caractère -> on a fini *)
                  Buffer.clear string_buffer;                               
                  STRING s }
    | '\\''"'   { Buffer.add_char string_buffer '"'; string_const lexbuf }  (* Guillemet  *)
    | '\\' _    { Buffer.add_string string_buffer (Lexing.lexeme lexbuf);   (* Permet d'ajouter \n, \t *) 
                  string_const lexbuf}
    | newline   { failwith "Chaîne de caractères non terminée" }            (* nouvelle ligne -> erreur *)
    | _         { Buffer.add_string string_buffer (Lexing.lexeme lexbuf);   (* n'importe quel caractère *)
                  string_const lexbuf }
    |eof        { failwith "Chaîne de caractères non terminée" }            (* fin du fichier -> erreur *)