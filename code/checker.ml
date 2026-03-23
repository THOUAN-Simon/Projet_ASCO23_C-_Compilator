open Ast

(* L'AST reçu par ce module est simplifié dans main.ml : les char sont des int, et les double sont des float *)

(* Environnement global (fonctions et déclarations globales) *)
type env = {
  mutable vars: (string * typ) list;
  mutable funcs: (string * typ * param list) list;
}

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

exception Type_error of string
exception Scope_error of string

(* Déterminer si une fonction existe *)
let func_exists name funcs = 
  List.exists (fun (fname, _, _) -> fname = name) funcs

(* Tester l'égalité de deux types *)
let rec types_equal t1 t2 = 
  t1.base = t2.base && t1.pointers = t2.pointers

(* Vérificateur de portée *)
let check_scope file = 
  let env = {
    vars = [];
    funcs = [];
  } in

  (* Vérification de la déclaration/définition des symboles utilisés *)
  let rec check_expr_scope local_vars expr =
    match expr with
    | Var name ->
      if not (List.mem_assoc name local_vars || List.mem_assoc name env.vars) then
        raise (Scope_error ("Variable " ^ name ^ " non déclarée"))
    | Const _ -> ()
    | Call (name, args) -> 
      (* Vérifier que le nom existe, soit comme fonction, soit comme variable, on vérifie le type plus tard *)
      if not (func_exists name env.funcs || List.mem_assoc name local_vars || List.mem_assoc name env.vars) then
        raise (Scope_error ("Fonction ou variable " ^ name ^ " non déclarée"));
      List.iter (check_expr_scope local_vars) args
    | ArrayAccess (e1, e2) ->
      check_expr_scope local_vars e1;
      check_expr_scope local_vars e2;
    | SizeOf _ -> ()
    | Unary (_, e) -> 
      check_expr_scope local_vars e
    | Binary (e1, _, e2) ->
      check_expr_scope local_vars e1;
      check_expr_scope local_vars e2
    | Cast (_, e) ->
      check_expr_scope local_vars e
    | Paren e -> 
      check_expr_scope local_vars e
  in

  let rec check_instr_scope local_vars instr = 
    match instr with
    | Expr e ->
      check_expr_scope local_vars e
    | Empty -> ()
    | Block (decls, instrs) -> 
      (* Vérifier les doublons dans le bloc actuel, pas dans les portées du dessus *)
      let current_block_vars = ref [] in
      List.iter (fun decl ->
        List.iter (fun name ->
          if List.mem_assoc name !current_block_vars then
            raise (Scope_error ("Variable " ^ name ^ " déclarée plusieurs fois dans le même bloc"))
          else 
            current_block_vars := (name, decl.typ) :: !current_block_vars 
          ) decl.names
        ) decls;
      (* Nouvel environnement en ajoutant les variables du bloc aux variables parentes, l'ordre est important
        puisqu'en parcourant la liste on tombe sur la variable locale avant la variable globale *)
      let new_local_vars = !current_block_vars @ local_vars in
      List.iter (check_instr_scope new_local_vars) instrs
    | Return e_opt ->
      (match e_opt with
        | Some e -> check_expr_scope local_vars e
        | None -> ()
      )
    | If (e, i1, i2_opt) ->
      check_expr_scope local_vars e;
      check_instr_scope local_vars i1;
      (match i2_opt with
        | Some i2 -> check_instr_scope local_vars i2
        | None -> ())
    | While (e, i) ->
      check_expr_scope local_vars e;
      check_instr_scope local_vars i
    | DoWhile (i, e) ->
      check_instr_scope local_vars i;
      check_expr_scope local_vars e;
    | For (e1, e2, e3, i) -> 
      (match e1 with Some e -> check_expr_scope local_vars e | None -> ());
      (match e2 with Some e -> check_expr_scope local_vars e | None -> ());
      (match e3 with Some e -> check_expr_scope local_vars e | None -> ());
      check_instr_scope local_vars i
  in

  (* Traiter les déclarations dans l'ordre, en vérifiant chaque fonction avec seulement
     les symboles déclarés avant elle *)
  List.iter (function
    | GlobalDecl decl ->
      (* variables globales *)
      List.iter (fun name -> 
          if List.mem_assoc name env.vars then
            raise (Scope_error ("Variable " ^ name ^ " déclarée plusieurs fois"))
          else 
            env.vars <- (name, decl.typ) :: env.vars
        ) decl.names
    | FuncDef fd -> 
      if func_exists fd.name env.funcs then
        raise (Scope_error ("Fonction " ^ fd.name ^ " définie plusieurs fois"))
      else begin
        (* ajouter la foction actuelle pour permettre un appel récursif *)
        let old_funcs = env.funcs in
        env.funcs <- (fd.name, fd.return_type, fd.params) :: env.funcs;
        
        (* corps de la fonction *)
        let local_vars = List.map (fun p -> (p.param_name, p.param_type)) fd.params in
        (try
          (match fd.body with
            | Block (decls, instrs) -> 
              let new_local_vars = ref local_vars in
              List.iter (fun decl -> 
                List.iter (fun name -> 
                  new_local_vars := (name, decl.typ) :: !new_local_vars
                ) decl.names
              ) decls;
              List.iter (check_instr_scope !new_local_vars) instrs
            | _ ->
              failwith "Le corps d'une fonction doit être un bloc")
        with e ->
          env.funcs <- old_funcs;
          raise e)
      end
  ) file

(* Vérificateur de types *)
let check_types file = 
  let env = {
    vars = [];
    funcs = [];
  } in

  (* Collecte des définitions de fonctions et déclarations de variables *)
  List.iter (function
    | GlobalDecl decl -> 
      List.iter (fun name -> 
        env.vars <- (name, decl.typ) :: env.vars 
      ) decl.names
    | FuncDef fd ->
      env.funcs <- (fd.name, fd.return_type, fd.params) :: env.funcs
  ) file;

  let rec get_expr_type local_vars expr =
    match expr with
    | Var name ->
      (try 
        List.assoc name local_vars
      with Not_found -> 
        try
          List.assoc name env.vars
        with Not_found ->
          raise (Type_error ("Variable " ^ name ^ " introuvable")))
    | Const (IntConst _) ->
      { base = Int; modifiers = []; pointers = 0 }
    | Const (FloatConst _) -> 
      { base = Float; modifiers = []; pointers = 0 } 
    | Const (StringConst _) -> 
      { base = Int; modifiers = []; pointers = 1 }    (* simplifie char* en int* *)
    | Call (name, args) ->
      (* vérifier si le nom n'est pas actuellement celui d'une variable locale ou globale *)
      if List.mem_assoc name local_vars then
        let var_type = List.assoc name local_vars in
        raise (Type_error ("Tentative d'appel de " ^ name ^ " qui est une variable de type " ^ 
                          string_of_typ var_type ^ ", pas une fonction"))
      else if List.mem_assoc name env.vars then
        let var_type = List.assoc name env.vars in
        raise (Type_error ("Tentative d'appel de " ^ name ^ " qui est une variable de type " ^ 
                          string_of_typ var_type ^ ", pas une fonction"))
      else
        (try 
          let _, ret_type, params = List.find (fun (fname, _, _) -> fname = name) env.funcs in
          (* nombre d'argument *)
          if List.length args <> List.length params then
            raise (Type_error ("La fonction " ^ name ^ " attend " ^ 
                             string_of_int (List.length params) ^ " argument(s) mais " ^
                             string_of_int (List.length args) ^ " fourni(s)"));
          (* types des arguments *)
          List.iter2 (fun arg param ->
            let arg_type = get_expr_type local_vars arg in
            if not (types_equal arg_type param.param_type) then
              raise (Type_error ("Argument de type " ^ string_of_typ arg_type ^ 
                                " fourni, mais " ^ string_of_typ param.param_type ^ 
                                " attendu pour la fonction " ^ name))
          ) args params;
          ret_type
        with Not_found -> 
          raise (Type_error ("Fonction " ^ name ^ " introuvable")))
    | ArrayAccess (e1, e2) -> 
      let t1 = get_expr_type local_vars e1 in
      let t2 = get_expr_type local_vars e2 in
      if t2.pointers = 0 && t2.base = Int then
        if t1.pointers > 0 then
          { t1 with pointers = t1.pointers - 1}
        else 
          raise (Type_error ("Impossible d'indexer un " ^ string_of_typ t1))
      else
        raise (Type_error ("L'index d'un tableau doit être un int (reçu: " ^ string_of_typ t2 ^ ")")) 
    | SizeOf _ -> 
      { base = Int; modifiers = []; pointers = 0}
    | Unary (Not, e) -> 
      let t = get_expr_type local_vars e in
      if t.base = Int && t.pointers = 0 then
        { base = Int; modifiers = []; pointers = 0 }
      else 
        raise (Type_error ("La négation logique nécessite un opérande int (reçu: " ^ string_of_typ t ^ ")"))
    | Unary (Deref, e) -> 
      let t = get_expr_type local_vars e in
      if t.pointers > 0 then
        { t with pointers = t.pointers - 1 }
      else
        raise (Type_error ("Impossible de déréférencer un " ^ (string_of_typ t)))
    | Unary(Addr, e) -> 
      let t = get_expr_type local_vars e in
      { t with pointers = t.pointers + 1 }
    | Unary(Sizeof, _) -> 
      { base = Int; modifiers = []; pointers = 0 }
    | Binary (e1, op, e2) -> 
      let t1 = get_expr_type local_vars e1 in
      let t2 = get_expr_type local_vars e2 in
      (match op with
        | Add | Sub | Mul | Div ->
          if types_equal t1 t2 && (t1.base = Int || t1.base = Float) then
            t1
          else
            raise (Type_error ("Opération arithmétique: types incompatibles (" ^ 
                              string_of_typ t1 ^ " et " ^ string_of_typ t2 ^ ")"))
        | Mod ->
          if types_equal t1 t2 && t1.base = Int then
            t1 
          else
            raise (Type_error ("Modulo: nécessite deux int (reçu: " ^ 
                              string_of_typ t1 ^ " et " ^ string_of_typ t2 ^ ")"))
        | Lt | Gt | Lte | Gte | Eq | Neq ->
            if types_equal t1 t2 then
              { base = Int; modifiers = []; pointers = 0 }
            else
              raise (Type_error ("Comparaison: types incompatibles (" ^ 
                                string_of_typ t1 ^ " =/= " ^ string_of_typ t2 ^ ")"))
        | And | Or ->
          if t1.base = Int && t1.pointers = 0 && t2.base = Int && t2.pointers = 0 then
            { base = Int; modifiers = []; pointers = 0 }
          else
            raise (Type_error ("Opération logique: nécessite deux int (reçu: " ^ 
                              string_of_typ t1 ^ " et " ^ string_of_typ t2 ^ ")"))
        | Assign | AddAssign | SubAssign | MulAssign | DivAssign | ModAssign ->
          if types_equal t1 t2 then
            t1
          else
            raise (Type_error ("Affectation: types incompatibles (" ^ 
                              string_of_typ t1 ^ " et " ^ string_of_typ t2 ^ ")")))
    | Cast (t, _) -> t
    | Paren e -> get_expr_type local_vars e
  in

  let rec check_expr_type local_vars _expr =
    let _ = get_expr_type local_vars _expr in
    ()
  in

  let rec check_instr_type expected_return_type local_vars instr =
    match instr with
    | Expr e -> check_expr_type local_vars e
    | Empty -> ()
    | Block (decls, instrs) ->
      let new_local_vars = ref local_vars in
      List.iter (fun decl -> 
        List.iter (fun name -> 
          new_local_vars := (name, decl.typ) :: !new_local_vars
        ) decl.names
      ) decls;
      List.iter (check_instr_type expected_return_type !new_local_vars) instrs
    | Return (Some e) ->
      let return_type = get_expr_type local_vars e in
      if not (types_equal return_type expected_return_type) then
        raise (Type_error ("Valeur de retour de type " ^ string_of_typ return_type ^ 
                          " incompatible avec le type de retour attendu " ^ 
                          string_of_typ expected_return_type))
    | Return None -> 
      if expected_return_type.base <> Void then
        raise (Type_error ("Return vide dans une fonction qui doit retourner " ^ 
                          string_of_typ expected_return_type))
    | If (e, i1, i2_opt) ->
      let cond_type = get_expr_type local_vars e in
      if cond_type.pointers > 0 then
        raise (Type_error ("Condition de type " ^ string_of_typ cond_type ^ 
                          " invalide"));
      check_instr_type expected_return_type local_vars i1;
      (match i2_opt with
        | Some i2 -> check_instr_type expected_return_type local_vars i2
        |None -> ())
    | While (e, i) ->
      let cond_type = get_expr_type local_vars e in
      if cond_type.pointers > 0 then
        raise (Type_error ("Condition de type " ^ string_of_typ cond_type ^ 
                          " invalide"));
      check_instr_type expected_return_type local_vars i
    | DoWhile(i, e) -> 
      check_instr_type expected_return_type local_vars i;
      let cond_type = get_expr_type local_vars e in
      if cond_type.pointers > 0 then
        raise (Type_error ("Condition de type " ^ string_of_typ cond_type ^ 
                          " invalide"))
    | For (e1, e2, e3, i) ->
      (match e1 with Some e -> check_expr_type local_vars e | None -> ());
      (match e2 with Some e -> 
        let cond_type = get_expr_type local_vars e in
        if cond_type.pointers > 0 then
          raise (Type_error ("Condition de type " ^ string_of_typ cond_type ^ 
                            " invalide"))
       | None -> ());
      (match e3 with Some e -> check_expr_type local_vars e | None -> ());
      check_instr_type expected_return_type local_vars i
  in

  List.iter (function 
    | FuncDef fd -> 
      let local_vars = List.map (fun p -> (p.param_name, p.param_type)) fd.params in
      check_instr_type fd.return_type local_vars fd.body
    | _ -> ()
  ) file