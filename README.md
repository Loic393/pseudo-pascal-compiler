# Compilateur de Pseudo-Pascal

## Description

L'objectif du projet est de créer un début de compilateur pseudo-Pascal. Le programme doit être capable de :
- Vérifier si le code d'un fichier est en pseudo-Pascal correct ; et indiquer les endroits où il y a d'éventuelles erreurs de synthaxe.
- Vérifier si les variables sont bien définies avant d'être utilisées.
- Visualiser un programme sous forme d'arbre synthaxique.

Des fichiers tests contenant des exemples de code pseudo-Pascal, corrects ou incorrects, sont disponibles dans le dossier **__test\_files__**.
Retrouvez plus de détails et d'explications dans le **[rapport](pres/Rapport_ASCO_REGNIER_LOIC.pdf)** situé dans le dossier **__pres__**.

## Languages et Outils

- Ocaml
- Ocamlyacc et Ocamllex
  
## Utilisation

```
$ make
Type "make lexpar" first.
Then "make main" or "make printAST".
```
L'exécutable __main__ permet de réaliser les 2 premières fonctionnalités, __printAST__ permet d'afficher l'arbre synthaxique.

```
$ ./bin/main test_files/OK/a.p
test_files/OK/a.p :
  Correct scope.
  Well typed.

$ ./bin/main test_files/KO/reservedkeyword.p
test_files/KO/reservedkeyword.p :
  Syntax error line 2, characters 4 to 10:

2 | var repeat : integer;
        ^^^^^^

$ ./bin/printAST test_files/OK/divbyzero.p
----------------------------|test_files/OK/divbyzero.p|----------------------------

Abstract Syntax Tree :
Program(
    None,
    None,
    Bloc(
        Cond(
            Expr(true),
            Proc(writeln,Int(10)),
            Proc(writeln,
                Op(Div,Int(1),
                Int(0))
            )
        )
    )
)
```
On peut fournir plusieurs fichiers à la fois : ```$ ./bin/main test_files/KO/*```

NB: L'AST ne peut être pas être réalisé s'il y a une erreur dans le programme