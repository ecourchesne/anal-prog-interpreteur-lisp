# PseudoLisp - projet INF1018

Interpréteur pour PseudoLisp fait en F#. Il exécute le programme, génère le PlantUML et affiche l'arbre d'appel.

Membres de l'équipe :  
\- Étienne Courchesne  
\- Angela Martel  
\- Félix Lefebvre  
\- Gabriel Esat  
\- Alexis Ossene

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
- Purity.fs : détection des fonctions pures (bonus)
- Interpreter.fs : exécute l'AST et construit l'arbre d'appel (CallNode)
- CallTree.fs : affiche l'arbre d'appel
- PlantUml.fs : génère le PlantUML
- Png.fs : génère le PNG du diagramme (bonus)
- Program.fs : point de départ

## Ce qui est supporté

list, + - \* /, printf, printfn, < > <= >= = /=, if, when, defun, let, set, map, reduce

Les fonctions récursives fonctionnent aussi.

## BONUS

- Récursion : `exempleRec.txt`  
  Admet la récursion.  
  Exemple:
  
  ```
  Fibo(6) -> 8  
  Fact(5) -> 120
  ```
  
- Erreurs avec numéro de ligne : `exempleErreur.txt`  
  Résultat :
  
  ```
  Détection d'erreur et ligne précisée
  ```
  
  Exemple :
  
  ```
  Erreur à la ligne 5 : La fonction triple n'existe pas.
  ```
  
- PNG automatique : `diagramme.png` est créé à chaque exécution (`--sans-png` pour l'éviter).
  
- Fonctions pures : section affichée à la fin de la sortie  
  Résultat:  
  Détection des fonctions pures et impures, affichage, modification globale, propagation de l'impureté et récursion.
  
  ```
    Exemple :
    --- Fonctions pures ---
        add-taxes : pure
        calculate : pure
    --- Fin des fonctions pures ---
  ```
  

Pas de support des macros.

## Limites

- Une fonction reçue en paramètre ne peut pas être appelée directement, seulement avec map ou reduce.
- Reduce sur une liste vide fait planter le programme.

## Références

- Streams.fs et Combinators.fs : projet PseudoForth du cours INF1018 (W. Flageol)