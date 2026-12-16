# PseudoLisp - projet INF1018

Interpréteur pour PseudoLisp fait en F#. Il exécute le programme, génère le PlantUML et affiche l'arbre d'appel.

Membres de l'équipe : 
    - Étienne Courchesne
    - Angela Martel
    - Félix Lefebvre
    - Gabriel Esat
    - Alexis Ossene

## Lancer le programme

```
dotnet run -- exemple1.txt
```

Sans fichier, il prend exemple1.txt par défaut.

## Lancer les tests

Depuis la racine du dépôt :

```
dotnet test
```

## Structure

L'ordre des fichiers dans le .fsproj est important : un fichier peut seulement utiliser ceux qui sont au-dessus.

- Streams.fs / Combinators.fs : repris du cours (PseudoForth)
- Lexer.fs : texte -> tokens
- Semantic.fs : tokens -> listes entre parenthèses (SExpr) -> AST (Instruction)
- Interpreter.fs : exécute l'AST et construit l'arbre d'appel (CallNode)
- CallTree.fs : affiche l'arbre d'appel
- PlantUml.fs : génère le PlantUML
- Program.fs : point de départ

## Ce qui est supporté

list, + - \* /, printf, printfn, < > <= >= = /=, if, when, defun, let, set, map, reduce

Les fonctions récursives fonctionnent aussi.

## Limites

- une fonction reçue en paramètre ne peut pas être appelée directement, seulement avec map ou reduce
- reduce sur une liste vide fait planter le programme

## Références

- Streams.fs et Combinators.fs : projet PseudoForth du cours INF1018 (W. Flageol)