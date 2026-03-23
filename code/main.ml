open Ast

let usage () = 
  Printf.printf "Usage: cmoins [options] <fichier.c>\n";
  Printf.printf "Options:\n";
  Printf.printf "  --dot\t\t Affiche l'AST au format dot\n";
  Printf.printf "  --print\t Affiche l'AST avant la vérification\n";
  exit 1

(* Simplifie l'AST pour n'avoir que des int et des float *)
let simplify_ast ast =
  let simplify_type typ =
    let new_base = match typ.base with
      | Char -> Int    
      | Double -> Float 
      | other -> other
    in
    { typ with base = new_base }
  in

  (* Simplifie une expression *)
  let rec simplify_expr expr =
    match expr with
    | Var _ -> expr
    | Const _ -> expr
    | Call (name, args) -> Call (name, List.map simplify_expr args)
    | ArrayAccess (e1, e2) -> ArrayAccess (simplify_expr e1, simplify_expr e2)
    | SizeOf typ -> SizeOf (simplify_type typ)
    | Unary (op, e) -> Unary (op, simplify_expr e)
    | Binary (e1, op, e2) -> Binary (simplify_expr e1, op, simplify_expr e2)
    | Cast (typ, e) -> Cast (simplify_type typ, simplify_expr e)
    | Paren e -> Paren (simplify_expr e)
  in

  (* Simplifie une instruction *)
  let rec simplify_instr instr =
    match instr with
    | Expr e -> Expr (simplify_expr e)
    | Empty -> Empty
    | Block (decls, instrs) ->
        let new_decls = List.map (fun d -> 
          { d with typ = simplify_type d.typ }
        ) decls in
        let new_instrs = List.map simplify_instr instrs in
        Block (new_decls, new_instrs)
    | Return None -> Return None
    | Return (Some e) -> Return (Some (simplify_expr e))
    | If (e, i1, None) -> If (simplify_expr e, simplify_instr i1, None)
    | If (e, i1, Some i2) -> If (simplify_expr e, simplify_instr i1, Some (simplify_instr i2))
    | While (e, i) -> While (simplify_expr e, simplify_instr i)
    | DoWhile (i, e) -> DoWhile (simplify_instr i, simplify_expr e)
    | For (e1, e2, e3, i) ->
        For (
          Option.map simplify_expr e1,
          Option.map simplify_expr e2,
          Option.map simplify_expr e3,
          simplify_instr i
        )
  in

  (* Simplifie un élément de niveau supérieur *)
  let simplify_top_level = function
    | GlobalDecl d -> GlobalDecl { d with typ = simplify_type d.typ }
    | FuncDef fd ->
        FuncDef {
          return_type = simplify_type fd.return_type;
          name = fd.name;
          params = List.map (fun p -> 
            { p with param_type = simplify_type p.param_type }
          ) fd.params;
          body = simplify_instr fd.body;
        }
  in

  List.map simplify_top_level ast
    
let () = 
  if Array.length Sys.argv < 2 then usage ();
  
  let dot_mode = ref false in
  let print_mode = ref false in
  let input_file = ref "" in
  
  for i = 1 to Array.length Sys.argv - 1 do
    match Sys.argv.(i) with
    | "--dot" -> dot_mode := true
    | "--print" -> print_mode := true
    | arg when String.length arg > 0 && arg.[0] = '-' ->
        Printf.eprintf "Option inconnue: %s\n" arg;
        usage ()
    | arg -> input_file := arg
  done;
  
  if !input_file = "" then (
    Printf.eprintf "Erreur: aucun fichier spécifié\n";
    usage ()
  );

  if not (Sys.file_exists !input_file) then (
    Printf.eprintf "Erreur: fichier %s inexistant\n" !input_file;
    exit 1
  );
  
  let ic = open_in !input_file in
  let lexbuf = Lexing.from_channel ic in
  
  try 
    let ast = Parser.file Lexer.lex lexbuf in
    close_in ic;

    if !dot_mode then (
      Dot.dot_of_ast ast
    ) else (
      
      (* affichage du contenu du fichier si --print est activé *)
      if !print_mode then (
        Printf.printf "\027[1m=== Contenu du fichier ===\027[0m\n\n";
        Printf.printf "\027[3m"; (* italic *)
        List.iter ( function
      | GlobalDecl d ->
        Printf.printf "%s %s\n"
          (Printer.string_of_typ d.typ)
          (String.concat ", " d.names)
      | FuncDef fd -> 
        Printf.printf "%s %s("
          (Printer.string_of_typ fd.return_type) fd.name;
        Printf.printf "%s)\n"
          (String.concat ", " (List.map (fun p ->
            Printer.string_of_typ p.param_type ^ " " ^ p.param_name 
            ) fd.params));
        (match fd.body with
          | Block _ -> Printf.printf "%s" (Printer.string_of_instr "  " fd.body)
          | _ -> Printf.printf "\t\027[31mErreur: le corps doit être un bloc\027[0m")
        ) ast;
        Printf.printf "\027[0m\n"
      );

      (* Simplification de l'AST pour le checker (char->int, float->double) *)
      let simplified_ast = simplify_ast ast in

      Printf.printf "\027[1m=== Analyse sémantique ===\027[0m\n\n";    
      Printf.printf "\027[3mVérification des portées...\027[0m\n";
      (try 
        Checker.check_scope simplified_ast;
        Printf.printf "\t\027[32mRéussite\027[0m\n"
      with
        | Checker.Scope_error msg ->
          Printf.printf "\t\027[31mErreur de portée: %s\027[0m\n" msg;
          exit 1
        | e ->
          Printf.printf "\t\027[31mErreur: %s\027[0m\n" (Printexc.to_string e);
          exit 1);

      Printf.printf "\n\027[3mVérification des types...\027[0m\n";
      flush stdout;
      (try 
        Checker.check_types simplified_ast;
        Printf.printf "\t\027[32mRéussite\027[0m\n"
      with
        | Checker.Type_error msg -> 
          Printf.printf "\t\027[31mErreur de type: %s\027[0m\n" msg;
          exit 1
        | e ->
          Printf.printf "\t\027[31mErreur: %s\027[0m\n" (Printexc.to_string e);
          exit 1);

      Printf.printf "\nRéussite des vérifications des portées et des types \n"
    )
  with 
  | Parsing.Parse_error ->
    Printf.eprintf "Erreur de syntaxe. Lecture arrêtée à L%d:C%d\n"
      (Lexing.lexeme_start_p lexbuf).Lexing.pos_lnum
      ((Lexing.lexeme_start_p lexbuf).Lexing.pos_cnum - 
       (Lexing.lexeme_start_p lexbuf).Lexing.pos_bol);
    exit 1
  | Failure msg ->
    Printf.eprintf "Erreur: %s\n" msg;
    exit 1
  | e ->
    Printf.eprintf "Erreur innatendue: %s\n" (Printexc.to_string e);
    exit 1