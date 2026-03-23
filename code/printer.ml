open Ast

(* Ce fichier définit des fonctions permettant de réécrire le fichier à partir de l'AST *)

let rec string_of_typ typ =
  let base_str = match typ.base with
    | Void -> "void"
    | Char -> "char"
    | Int -> "int"
    | Float -> "float"
    | Double -> "double"
  in
  let ptr_str = String.make typ.pointers '*' in
  base_str ^ ptr_str

let rec string_of_expr = function
  | Var name -> name
  | Const (IntConst n) -> string_of_int n
  | Const (FloatConst f) -> string_of_float f
  | Const (StringConst s) -> "\"" ^ s ^ "\""
  | Call (name, args) -> 
    name ^ "(" ^ String.concat ", " (List.map string_of_expr args) ^ ")"
  | ArrayAccess (e1, e2) -> 
    string_of_expr e1 ^ "[" ^ string_of_expr e2 ^ "]"
  | SizeOf t -> "sizeof(" ^ string_of_typ t ^ ")"
  | Unary (Not, e) -> "!" ^ string_of_expr e
  | Unary (Deref, e) -> "*" ^ string_of_expr e
  | Unary (Addr, e) -> "&" ^ string_of_expr e
  | Unary (Sizeof, e) -> "sizeof(" ^ string_of_expr e ^ ")"
  | Binary (e1, op, e2) -> 
    let op_str = match op with
      | Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/" | Mod -> "%" 
      | Lt -> "<" | Gt -> ">" | Lte -> "<=" | Gte -> ">+"
      | Eq -> "==" | Neq -> "!=" | And -> "&&" | Or -> "||"
      | Assign -> "=" | AddAssign -> "+=" | SubAssign -> "-=" | MulAssign -> "*=" | DivAssign -> "/=" | ModAssign -> "%="
    in
    "(" ^ string_of_expr e1 ^ " " ^ op_str ^ " " ^ string_of_expr e2 ^ ")"
  | Cast (t, e) -> "((" ^ string_of_typ t ^ ")" ^ string_of_expr e ^ ")"
  | Paren e -> "(" ^ string_of_expr e ^ ")"

let rec string_of_instr indent = function
  | Expr e -> indent ^ string_of_expr e ^ " ;\n"
  | Empty -> indent ^ ";\n"
  | Block (decls, instrs) -> 
    indent ^ "{\n" ^
    (String.concat "" (List.map (fun d ->
      indent ^ "  " ^ string_of_typ d.typ ^ " " ^ 
      String.concat ", " d.names ^ ";\n"
      ) decls)) ^
    (String.concat "" (List.map (string_of_instr (indent ^ "  ")) instrs)) ^
    indent ^ "}\n"
  | Return (Some e) -> 
    indent ^ "return " ^ string_of_expr e ^ ";\n"
  | Return None ->
    indent ^ "return;\n"
  | If (e, i1, i2_opt) ->
    let if_part = indent ^ "if (" ^ string_of_expr e ^ ") " ^
      (match i1 with 
        | Block _ -> "\n" ^ string_of_instr indent i1 
        | If _ -> "\n" ^ string_of_instr (indent ^ "  ") i1
        | _ -> "\n" ^ string_of_instr (indent ^ "  ") i1)
    in
    (match i2_opt with
      | Some i2 ->
        if_part ^ indent ^ "else " ^
        (match i2 with
          | Block _ -> "\n" ^ string_of_instr indent i2
          | If _ ->
            (match string_of_instr indent i2 with
              | s when String.length s > 0 -> 
                  String.sub s (String.length indent) (String.length s - String.length indent)
              | s -> s)
          | _ -> "\n" ^ string_of_instr (indent ^ "  ") i2)
      | None -> if_part)
  | While (e, i) ->
    indent ^ "while (" ^ string_of_expr e ^ ") " ^ 
    (match i with
      |Block _ -> "\n" ^ string_of_instr indent i
      | _ -> string_of_instr "" i)
  | DoWhile (i, e) ->
    indent ^ "do\n" ^ string_of_instr (indent ^ "  ") i ^ indent ^ "while (" ^ string_of_expr e ^ ");\n" 
  | For (e1, e2, e3, i) ->
    let e1_str = match e1 with Some e -> string_of_expr e | None -> "" in 
    let e2_str = match e2 with Some e -> string_of_expr e | None -> "" in 
    let e3_str = match e3 with Some e -> string_of_expr e | None -> "" in
    indent ^ "for (" ^ e1_str ^ "; " ^ e2_str ^ "; " ^ e3_str ^ ") " ^
    (match i with
      | Block _ -> "\n" ^ string_of_instr indent i
      | _ -> string_of_instr "" i)
