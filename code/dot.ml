open Ast

(* Ce fichier définit des fonctions permettant d'afficher l'AST au format dot *)

let escape_dot_string s =
  let s = String.concat "\\n" (String.split_on_char '\n' s) in
  let s = String.concat "\\\"" (String.split_on_char '"' s) in
  s

let counter = ref 0
let new_id () =
  counter := !counter + 1;
  !counter

let rec dot_of_expr e =
  let id = new_id () in
  let (label, children) = match e with
    | Var name -> ("Var: " ^ name, [])
    | Const (IntConst n) -> ("IntConst: " ^ string_of_int n, [])
    | Const (FloatConst f) -> ("FloatConst: " ^ string_of_float f, [])
    | Const (StringConst s) -> ("StringConst: \\\"" ^ escape_dot_string s ^ "\\\"", [])
    | Call (name, args) -> ("Call: " ^ name, List.map dot_of_expr args)
    | ArrayAccess (e1, e2) -> ("ArrayAccess", [dot_of_expr e1; dot_of_expr e2])
    | SizeOf t -> ("SizeOf: " ^ Printer.string_of_typ t, [])
    | Unary (op, e) -> 
        let op_str = match op with Not -> "!" | Deref -> "*" | Addr -> "&" | Sizeof -> "sizeof" in
        ("Unary: " ^ op_str, [dot_of_expr e])
    | Binary (e1, op, e2) ->
        let (label_prefix, op_str) = match op with
          | Add -> ("Binary", "+") | Sub -> ("Binary", "-") | Mul -> ("Binary", "*") 
          | Div -> ("Binary", "/") | Mod -> ("Binary", "%")
          | Lt -> ("Binary", "<") | Gt -> ("Binary", ">") 
          | Lte -> ("Binary", "<=") | Gte -> ("Binary", ">=")
          | Eq -> ("Binary", "==") | Neq -> ("Binary", "!=") 
          | And -> ("Binary", "&&") | Or -> ("Binary", "||")
          | Assign -> ("Assignment", "=") | AddAssign -> ("Assignment", "+=") 
          | SubAssign -> ("Assignment", "-=") | MulAssign -> ("Assignment", "*=") 
          | DivAssign -> ("Assignment", "/=") | ModAssign -> ("Assignment", "%=")
        in
        (label_prefix ^ ": " ^ op_str, [dot_of_expr e1; dot_of_expr e2])
    | Cast (t, e) -> ("Cast: " ^ Printer.string_of_typ t, [dot_of_expr e])
    | Paren e -> ("Paren", [dot_of_expr e])
  in
  Printf.printf "  node%d [label=\"%s\"];\n" id label;
  List.iter (fun (child_id, _) ->
    Printf.printf "  node%d -> node%d;\n" id child_id
  ) children;
  (id, label)

let rec dot_of_instr i =
  let id = new_id () in
  let (label, children) = match i with
    | Expr e -> ("Expr", [dot_of_expr e])
    | Empty -> ("Empty", [])
    | Block (decls, instrs) ->
        let decl_nodes = List.map (fun d ->
          let did = new_id () in
          Printf.printf "  node%d [label=\"Decl: %s %s\"];\n" 
            did (Printer.string_of_typ d.typ) (String.concat ", " d.names);
          (did, "")
        ) decls in
        let instr_nodes = List.map dot_of_instr instrs in
        ("Block", decl_nodes @ instr_nodes)
    | Return None -> ("Return", [])
    | Return (Some e) -> ("Return", [dot_of_expr e])
    | If (e, i1, None) -> ("If", [dot_of_expr e; dot_of_instr i1])
    | If (e, i1, Some i2) -> ("If-Else", [dot_of_expr e; dot_of_instr i1; dot_of_instr i2])
    | While (e, i) -> ("While", [dot_of_expr e; dot_of_instr i])
    | DoWhile (i, e) -> ("DoWhile", [dot_of_instr i; dot_of_expr e])
    | For (e1, e2, e3, i) ->
        let nodes = 
          (match e1 with Some e -> [dot_of_expr e] | None -> []) @
          (match e2 with Some e -> [dot_of_expr e] | None -> []) @
          (match e3 with Some e -> [dot_of_expr e] | None -> []) @
          [dot_of_instr i]
        in
        ("For", nodes)
  in
  Printf.printf "  node%d [label=\"%s\"];\n" id label;
  List.iter (fun (child_id, _) ->
    Printf.printf "  node%d -> node%d;\n" id child_id
  ) children;
  (id, label)

let dot_of_ast ast =
  Printf.printf "digraph AST {\n";
  Printf.printf "  node [shape=box];\n";
  let root_id = new_id () in
  Printf.printf "  node%d [label=\"Program\"];\n" root_id;
  
  List.iter (function
    | GlobalDecl d ->
        let id = new_id () in
        Printf.printf "  node%d [label=\"GlobalDecl: %s %s\"];\n"
          id (Printer.string_of_typ d.typ) (String.concat ", " d.names);
        Printf.printf "  node%d -> node%d;\n" root_id id
    | FuncDef fd ->
        let id = new_id () in
        let params_str = String.concat ", " (List.map (fun p ->
          Printer.string_of_typ p.param_type ^ " " ^ p.param_name
        ) fd.params) in
        Printf.printf "  node%d [label=\"FuncDef: %s %s(%s)\"];\n"
          id (Printer.string_of_typ fd.return_type) fd.name params_str;
        Printf.printf "  node%d -> node%d;\n" root_id id;
        let (body_id, _) = dot_of_instr fd.body in
        Printf.printf "  node%d -> node%d;\n" id body_id
  ) ast;
  
  Printf.printf "}\n"
