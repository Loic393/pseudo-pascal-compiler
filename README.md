# Compilateur de Pseudo-Pascal

## Description

L'objectif du projet est d'implémenter les vérifications qu'un compilateur effectue lors de son utilisation.  
Le programme doit être capable de :
- Vérifier si le code d'un fichier est écrit en pseudo-Pascal correct ; et indiquer l'emplacement d'éventuelles *erreurs de syntaxe*.
- Vérifier si les variables d'un programme sont *bien définies* avant d'être utilisées.
- Vérifier si toutes les expressions présentes sont bien du *type* attendu.
- Visualiser un programme sous forme d'*arbre syntaxique*.

Des fichiers tests contenant des exemples de code pseudo-Pascal, corrects ou incorrects, sont disponibles dans le dossier ***test\_files***.  
Retrouvez plus de détails et d'explications dans le **[rapport](pres/rapport_ASCO.pdf)** situé dans le dossier ***pres***.

## Languages et Outils

- Ocaml
- Ocamlyacc et Ocamllex
  
## Utilisation

```
$ make
Type "make lexpar" first.
Then "make main" or "make printAST".
```
L'exécutable *main* permet de vérifier les erreurs de *syntaxe*, de *scope* et de *type*.  
L'exécutable *printAST* permet d'afficher l'*arbre syntaxique*.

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

NB: L'AST ne peut être pas être réalisé s'il y a une erreur dans le programme.

## Auteur et Date

Initiallement développé en 2023, transféré depuis GitLab.  
Auteur : Loïc Régnier
