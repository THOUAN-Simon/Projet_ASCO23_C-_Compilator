(* Types  *)
type base_type =
  | Void
  | Char
  | Int
  | Float
  | Double

(* Modificateurs de types *)
type type_modifier = Signed | Unsigned | Short | Long

(* Type complet *)
type typ = {
  base: base_type;
  modifiers: type_modifier list;
  pointers: int; (* nombre de '*' *)
}

(* Constantes *)
type constant =
  | IntConst of int
  | FloatConst of float
  | StringConst of string

(* Opérateurs unaires *)
type unary_op = Not | Deref | Addr | Sizeof (* ! * & sizeof *)

(* Opérateurs binaires *)
type binary_op =
  | Add| Sub | Mul | Div | Mod                                          (* + - * / % *)
  | Lt | Gt | Lte | Gte | Eq | Neq                                      (* < > <= >= == != *)
  | And | Or                                                            (* && || *)
  | Assign | AddAssign | SubAssign | MulAssign | DivAssign | ModAssign  (* = += -= *= /= %= *)

(* Expressions *)
type expr =
  | Var of string                       (* identifiant *)
  | Const of constant                   (* constante *)
  | Call of string * expr list          (* appel de fonction *)
  | ArrayAccess of expr * expr          (* accès dans un tableau *)
  | SizeOf of typ                       (* sizeof *)
  | Unary of unary_op * expr            (* opérateur unaire *)
  | Binary of expr * binary_op * expr   (* opérateur binaire *)
  | Cast of typ * expr                  (* conversion explicite *)
  | Paren of expr                       (* expression parenthésée *)

(* Instructions *)
type instr = 
  | Expr of expr                                            (* expression *)
  | Empty                                                   (* vide *)
  | Block of decl list * instr list                         (* bloc *)
  | Return of expr option                                   (* return *)
  | If of expr * instr * instr option                       (* if ou if/else*)
  | While of expr * instr                                   (* while *)
  | DoWhile of instr * expr                                 (* do .. while *)
  | For of expr option * expr option * expr option * instr  (* for *)

(* Déclarations *)
and decl = {
  typ: typ;           (* type *)
  names: string list; (* identifiant(s) *)
}

(* Paramètre de fonction *)
type param = {
  param_type: typ;    (* type*)
  param_name: string; (* identifiant *)
}

(* Définition de fonction *)
type func_def = {
  return_type : typ;  (* type de retour *)  
  name: string;       (* identifiant de la fonction *)
  params: param list; (* paramètres de la fonction *)
  body: instr;        (* Block *)
}

(* Élements de plus haut niveau *)
type top_level =
  | GlobalDecl of decl  (* déclaration(s) globale(s) *)
  | FuncDef of func_def (* définition de fonction *)

type file = top_level list