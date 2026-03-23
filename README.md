# Analyseur Syntaxique et Sémantique pour le langage C-

## Auteurs
Ce projet a été réalisé en binôme par :
* **Nicolas JOURDAIN**
* **Simon THOUAN**

## Présentation du projet
Ce projet consiste en l'implémentation d'un compilateur fonctionnel (analyseur syntaxique et sémantique) pour le langage **C-**, un sous-ensemble simplifié du langage C. Le programme a été développé en **OCaml** en utilisant les outils de génération d'analyseurs **ocamllex** et **ocamlyacc**.

L'objectif principal est de transformer un code source C- en un Arbre de Syntaxe Abstraite (AST) et d'y appliquer des contrôles de validité sémantique.

## Spécification du Langage C-
Le langage reconnu par ce compilateur suit l'ensemble de règles exhaustif suivant, définies pour l'analyse sémantique :

### Structure du fichier
Un fichier C− contient une suite de déclarations (variables globales) et de définitions
de fonctions, dans un ordre quelconque.
On ignorera les lignes commençant par #. On utilisera les commentaires de C
(/* dans le commentaire /* toujours dedans */ en dehors) et de C++
(// jusqu’à la fin de la ligne).

### Types
* **Types de base** : Le langage supporte uniquement les entiers (`int`), les nombres à virgule flottante (`float`, `double`), les chaînes de caractères (`char`) et le type `void`, tous optionnellement préfixés par un ou plusieurs attributs parmi `signed` , `unsigned`, `short` et `long`, et optionnellement suffixés par une ou plusieurs `*` (pointeurs).

### Mot clés et structure du langage

* **Constantes** : Les constantes seront : 
- des constantes entières : un signe éventuel + ou - suivi soit d’une suite non vide
de chiffres entre 0 et 9 qui ne commence pas 0 (notation décimale), soit d’un 0
suivi d’une suite de chiffres entre 0 et 7 (notation octale), soit de 0x ou 0X suivi de
chiffres entre 0 et 9 et de lettres entre a et f (potentiellement en capitale) (notation
hexadécimale) ;
- des constantes flottantes : un signe éventuel + ou - suivi d’une partie entière constituée de chiffres de 0 à 9, d’un point, puis d’une partie décimale constituée de chiffres
de 0 à 9, puis d’un exposant formé par la lettre e ou E suivi d’un signe éventuel
suivi d’une suite non vide de chiffres entre 0 et 9. La partie entière ou la partie
décimale peuvent éventuellement être vide, mais pas les deux à la fois. Le point ou
la partie exposant peuvent être absents, mais pas les deux à la fois ;
- des constantes de chaînes de caractères : une suite de caractères entre deux " où on
peut faire apparaître le caractère " à condition qu’il soit préfixé de \, et sans retour
à la ligne. Deux constantes chaînes de caractères consécutives sont concaténées en
une seule.

* **Identifiants** : Les identifiants sont des suites non vides de lettres, de chiffres et d’underscore qui
commencent par une lettre ou un underscore.

* **Expressions** : Une expression peut être :
- soit un identifiant ;
- soit une constante ;
- soit un appel de fonction : un identifiant suivi d’une liste potentiellement vide
d’expressions séparées par des virgules, entre parenthèses (id(e, e, ..., e)) ;
- soit un accès dans un tableau : une expression suivie d’une autre entre crochets
(e[e]), prioritaire sur ce qui suit ;
- soit le mot clef sizeof suivi d’un type entre parenthèses (sizeof (t)) ;
- soit un déréférencement : une * suivi d’une expression (*e) ;
- soit une adresse : un & suivi d’une expression (&e) ;
- soit une conversion explicite : un type entre parenthèses suivi d’une expression ((t)
e) ;
- soit une négation !e, prioritaire sur ce qui suit ;
- soit une opération arithmétique binaire e op e où op est un de + - / * %, avec les
priorités usuelles, parenthésées à gauche ;
- soit une comparaison e op e où op est un de < > <= >= == != , moins prioritaires
que les opérations arithmétiques, parenthésées à gauche ;
- soit une opération logique binaire e op e où op est un de && ||, moins prioritaires
que les comparaisons, && prioritaire sur ||, parenthésées à gauche ;
- soit une affectation e op e où op est un de = += -= /= *= %=, moins prioritaires
que les opérations logiques, parenthésées à droite ;
- soit une expression entre parenthèses ((e)) .
  
* **Déclaration** : Une déclaration est un type suivi d’une liste d’identifiants séparés par des virgules,
puis un point-virgule (t id, id, ..., id;).

* **Instruction** : Une instruction peut être :
- soit une expression suivi d’un point-virgule (e;) ;
- soit l’instruction vide représentée par un point-virgule seul ;
- soit un bloc qui commence par une suite de déclaration, puis une suite d’instructions, le tout entre accolades ({ d ... d i ... i }) ; les suites peuvent être
vides ;
- soit un retour : le mot-clef return suivi d’une expression et d’un point-virgule
(return e;) ;
- soit une conditionnelle : le mot clef if, une expression entre parenthèses, une
instruction, le mot-clef else et une instruction (if (e) i else i) ; la partie else i
est optionnelle ; elle se rattache au if le plus proche qui n’a pas déjà de else ;
- soit une boucle while : le mot-clef while suivi d’une expression entre parenthèses
et d’une instruction (while (e) i)
- soit une boucle do while : le mot-clef do suivi d’une instruction, d’une expression
entre parenthèses et un point-virgule (do i while (e);) ;
- soit une boucle for : le mot-clef for suivi, entre parenthèses, de trois expressions
optionnelles séparées par deux point-virgules, puis une instruction (for (e?; e?;
e?) i)

* **Définition de fonction** : Une définition de fonction est un type de retour suivi d’un identifiant suivi, entre
parenthèses, d’une liste potentiellement vide de successions d’un type et d’un identifiant,
séparées par des virgules, le tout suivi d’un bloc (t id(t id, t id, ..., t id) { d ...
d i ... i }).

## Implémentation Technique
Le compilateur suit un pipeline de transformation et de vérification rigoureux :
Lexer -> Parser -> Simplification AST -> Analyse Sémantique.

### 1. Analyse Lexicale et Syntaxique (ocamllex & ocamlyacc)
Le parser ne se contente pas de reconnaître la grammaire ; il construit une structure de données récursive (Ast.file) représentant fidèlement le programme en entrée.

- Gestion des priorités : La grammaire gère les priorités opératoires classiques du C (ex: multiplication avant addition) et résout les conflits "dangling else".

- Le lexer supporte les opérateurs d'affectation composés (+=, *=, etc.), les pointeurs complexes et les différents formats de commentaires.

### 2. Simplification de l'AST (main.ml)
Une étape importante de ce projet est la réduction de la complexité de l'AST avant l'analyse sémantique :

- Unification des types : Pour simplifier les règles de gestion, les types char sont convertis en int et les double en float.

- Normalisation : Cela permet de réduire drastiquement le nombre de cas à traiter dans le vérificateur de types tout en respectant la sémantique du langage.

### 3. Analyse Sémantique (checker.ml)
L'analyse sémantique est divisée en deux passes distinctes sur l'AST simplifié :

- Vérification de portée (`check_scope`) :
Utilise un environnement mutable pour stocker les symboles globaux (fonctions et variables).
Gère les portées imbriquées (blocs { ... }) pour garantir qu'une variable n'est accessible que là où elle est définie.

- Vérification de types (`check_types`) :
Implémente une vérification stricte : aucune conversion implicite n'est autorisée.
Valide la cohérence des accès aux tableaux (pointeur + index entier) et les signatures des appels de fonctions.

### 4. Visualisation et Débogage
- Module Dot : Le projet intègre un générateur de fichiers .dot permettant de visualiser l'AST sous forme graphique, un outil indispensable pour valider la structure syntaxique sur des fichiers complexes.

- Printer : Un module de "Pretty Printing" permet de régénérer le code source à partir de l'AST pour vérifier la fidélité de l'analyse.

## Manuel Utilisateur

### Compilation
Le projet se compile à l'aide du Makefile fourni.
- Naviguez dans le répertoire du code :
  cd ./code

- Compilez le projet :
  make

### Exécution du compilateur
L'exécutable généré est nommé cmoins.

### Vérification standard
Pour lancer une analyse sémantique (portée et typage) sur un fichier source, lancez l'executable : 
    ./cmoins <fichier.c>
*Ajoutez l'option --print pour afficher le code source avant la vérification.*

### Génération de l'Arbre Syntaxique (AST)
Pour exporter l'arbre au format DOT (visualisable avec Graphviz) :
    ./cmoins --dot <fichier.c> | dot -T svg -o ast_image.svg

## Structure des Tests
Le répertoire Test/projet_cmoins contient la suite de tests utilisée pour valider le compilateur :

- Répertoire OK/ : Contient des programmes C- valides (tris, manipulations de tableaux, appels de fonctions) qui ne doivent déclencher aucune erreur.

- Répertoire KO/ : Contient des fichiers testant chaque cas d'erreur spécifique (erreurs lexicales, syntaxiques, de portée ou de typage).

Un script d'automatisation est disponible dans le dossier Test :
    ./run_tests.sh
