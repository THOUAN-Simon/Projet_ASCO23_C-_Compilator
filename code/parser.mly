%{
    open Ast

    (* construit un typ *)
    let make_typ base modifiers pointers = {
        base;
        modifiers;
        pointers;
    }

    (* traduit 'x T= y' par 'x = x T y'  *)
    let rec flatten_assign e = 
        match e with
        | Ast.Binary (left, Ast.AddAssign, right) ->
            Ast.Binary (left, Ast.Assign, Ast.Binary(left, Ast.Add, right))
        | Ast.Binary (left, Ast.SubAssign, right) ->
            Ast.Binary (left, Ast.Assign, Ast.Binary(left, Ast.Sub, right))
        | Ast.Binary (left, Ast.MulAssign, right) ->
            Ast.Binary (left, Ast.Assign, Ast.Binary(left, Ast.Mul, right))
        | Ast.Binary (left, Ast.DivAssign, right) -> 
            Ast.Binary (left, Ast.Assign, Ast.Binary(left, Ast.Div, right))
        | Ast.Binary (left, Ast.ModAssign, right) ->
            Ast.Binary (left, Ast.Assign, Ast.Binary(left, Ast.Mod, right))
        |_ -> e
%}

/* Tokens */
%token LPAREN RPAREN LBRACE RBRACE LBRACKET RBRACKET                            /* ( ) { } [ ] */
%token SEMICOLON COMMA STAR AMPERSAND NOT                                       /* ; , * & ! */
%token PLUS MINUS SLASH PERCENT                                                 /* + - / % */
%token ASSIGN PLUS_ASSIGN MINUS_ASSIGN STAR_ASSIGN SLASH_ASSIGN PERCENT_ASSIGN  /* = += *= /= %= */
%token EQ NEQ LT GT LTE GTE AND OR                                              /* == != < > <= >= && || */
%token VOID CHAR_KW INT_KW FLOAT_KW DOUBLE_KW SIGNED UNSIGNED SHORT LONG        /* KW pour Key Word et différencier des tokens ci-dessous */
%token IF ELSE WHILE DO FOR RETURN SIZEOF
%token <int> INT
%token <float> FLOAT
%token <string> STRING IDENT
%token EOF


/* Precedences */
%right ASSIGN PLUS_ASSIGN MINUS_ASSIGN STAR_ASSIGN SLASH_ASSIGN PERCENT_ASSIGN
%left OR
%left AND
%left EQ NEQ
%left LT GT LTE GTE
%left PLUS MINUS
%left STAR SLASH PERCENT
%right NOT AMPERSAND
%left LBRACKET
%nonassoc BELOW_ELSE
%nonassoc ELSE

%start file
%type <Ast.file> file

%%

/* Grammaire */

file:
    | item_list             { $1 }              /* contenu du fichier */
    | EOF                   { [] }              

item_list:
    | top_level             { [$1] }            /* éléments de plus haut niveau */
    | item_list top_level   { $1 @ [$2] }       

top_level:
    | global_decl   { Ast.GlobalDecl $1 }       /* déclaration globale */
    | func_def      { Ast.FuncDef $1 }          /* définition de fonction */

global_decl:
    | typ ident_list SEMICOLON                  /* type [identifiants] ;*/
        { { Ast.typ = $1; Ast.names = $2} }

/* Types  */

typ:
    | type_spec pointer_list                    /* type / pointeurs */
        { 
          let (base, mods) = $1 in
          make_typ base mods $2 
        }

type_spec:
    | base_type                 { ($1, []) }        /* type seul */
    // | base_type type_modifiers  { ($1, $2) }        /* type et attributs */
    | type_modifiers base_type  { ($2, $1) }        /* attributs et type */
    // | type_modifiers            { (Ast.Int, $1) }   /* attributs seuls => int */

base_type:
    | VOID       { Ast.Void }
    | CHAR_KW    { Ast.Char }
    | INT_KW     { Ast.Int }
    | FLOAT_KW   { Ast.Float }
    | DOUBLE_KW  { Ast.Double }

type_modifiers:
    | type_modifier             { [$1] }
    | type_modifiers type_modifier { $1 @ [$2] }

type_modifier:
    | SIGNED     { Ast.Signed }
    | UNSIGNED   { Ast.Unsigned }
    | SHORT      { Ast.Short }
    | LONG       { Ast.Long }

pointer_list:
    | /* vide */            { 0 }
    | pointer_list STAR     { $1 +  1}

ident_list:
    | IDENT                     { [$1] }
    | ident_list COMMA IDENT    { $1 @ [$3] }

/* Fonctions */

func_def:
    | typ IDENT LPAREN param_list RPAREN block 
        { { Ast.return_type = $1;
            Ast.name = $2;
            Ast.params = $4; 
            Ast.body = $6 } }

param_list:
    | /* vide */                    { [] }
    | param_decl                    { [$1] }
    | param_list COMMA param_decl   { $1 @ [$3] }

param_decl:
    | typ IDENT
        { { Ast.param_type = $1; Ast.param_name = $2 } }

/* Instructions */

block:
    | LBRACE decl_list instr_list RBRACE
        { Ast.Block ($2, $3) }

decl_list:
    | /* vide */        { [] }
    | decl_list decl    { $1 @ [$2] }

decl: 
    | typ ident_list SEMICOLON
        { { Ast.typ = $1; Ast.names = $2 } }

instr_list:
    | /* vide */        { [] }
    | instr_list instr  { $1 @ [$2] }

instr:
    | expr SEMICOLON                    { Ast.Expr $1 }
    | SEMICOLON                         { Ast.Empty }
    | block                             { $1 }
    | RETURN expr SEMICOLON             { Ast.Return (Some $2) }
    | RETURN SEMICOLON                  { Ast.Return None }
    | if_stmt                           { $1 }
    | WHILE LPAREN expr RPAREN instr    { Ast.While ($3, $5) }
    | DO instr WHILE LPAREN expr RPAREN SEMICOLON
        { Ast.DoWhile ($2,$5) }
    | FOR LPAREN expr_opt SEMICOLON expr_opt SEMICOLON expr_opt RPAREN instr    
        { Ast.For ($3, $5, $7, $9)}

if_stmt:
    | IF LPAREN expr RPAREN instr %prec BELOW_ELSE
        { Ast.If ($3, $5, None) }
    | IF LPAREN expr RPAREN instr ELSE instr
        { Ast.If ($3, $5, Some $7) }

expr_opt:
    | /* vide */    { None }
    | expr          { Some $1 }

/* Expressions_v2 */

expr:
    | IDENT                        { Ast.Var $1 }
    | INT                          { Ast.Const (Ast.IntConst $1) }
    | FLOAT                        { Ast.Const (Ast.FloatConst $1) }
    | string_literal               { Ast.Const (Ast.StringConst $1) }
    | expr LPAREN arg_list RPAREN {
        match $1 with
        | Ast.Var name -> Ast.Call (name, $3)
        | _ -> failwith "Seul un identifiant peut être appelé"
    }
    | expr LBRACKET expr RBRACKET  { Ast.ArrayAccess ($1, $3) }
    | SIZEOF LPAREN typ RPAREN     { Ast.SizeOf $3 }
    | STAR expr                    { Ast.Unary (Ast.Deref, $2) }
    | AMPERSAND expr               { Ast.Unary (Ast.Addr, $2) }
    | LPAREN typ RPAREN expr       { Ast.Cast ($2,$4) }
    | NOT expr                     { Ast.Unary (Ast.Not, $2) }
    | expr PLUS expr               { Ast.Binary ($1, Ast.Add, $3) } (* Peut-être qu'on peut écrire ça expr bop expr et donner les règles pour bop mais je ne connnais pas la syntaxe précise pour le faire*)
    | expr MINUS expr              { Ast.Binary ($1, Ast.Sub, $3) }
    | expr STAR expr               { Ast.Binary ($1, Ast.Mul, $3) }
    | expr SLASH expr              { Ast.Binary ($1, Ast.Div, $3) }
    | expr PERCENT expr            { Ast.Binary ($1, Ast.Mod, $3) }
    | expr LT expr                 { Ast.Binary ($1, Ast.Lt, $3) } (* même commentaire que pour bop *)
    | expr GT expr                 { Ast.Binary ($1, Ast.Gt, $3) }
    | expr LTE expr                { Ast.Binary ($1, Ast.Lte, $3) }
    | expr GTE expr                { Ast.Binary ($1, Ast.Gte, $3) }
    | expr EQ expr                 { Ast.Binary ($1, Ast.Eq, $3) }
    | expr NEQ expr                { Ast.Binary ($1, Ast.Neq, $3) }
    | expr OR expr                 { Ast.Binary ($1, Ast.Or, $3) } (* même commentaire que pour bop *)
    | expr AND expr                { Ast.Binary ($1, Ast.And, $3) }
    | expr ASSIGN expr             { Ast.Binary ($1, Ast.Assign, $3) } (* même commentaire que pour bop *)
    | expr PLUS_ASSIGN expr        { flatten_assign (Ast.Binary ($1, Ast.AddAssign, $3)) }
    | expr MINUS_ASSIGN expr       { flatten_assign (Ast.Binary ($1, Ast.SubAssign, $3)) }
    | expr STAR_ASSIGN expr        { flatten_assign (Ast.Binary ($1, Ast.MulAssign, $3)) }
    | expr SLASH_ASSIGN expr       { flatten_assign (Ast.Binary ($1, Ast.DivAssign, $3)) }
    | expr PERCENT_ASSIGN expr     { flatten_assign (Ast.Binary ($1, Ast.ModAssign, $3)) }
    | LPAREN expr RPAREN           { Ast.Paren $2 }

string_literal:
    | STRING                { $1 }
    | string_literal STRING { $1 ^ $2 }

arg_list:
    | /* vide */            { [] }
    | expr                  { [$1] }
    | arg_list COMMA expr   { $1 @ [$3] }
