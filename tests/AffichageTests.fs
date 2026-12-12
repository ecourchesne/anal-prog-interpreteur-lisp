module AffichageTests

open System
open Xunit
open Interpreter
open CallTree
open TestHelpers

/// Vérifie que la représentation des valeurs pour l'arbre place des
/// guillemets autour des textes afin de les différencier des identificateurs.
[<Fact>]
let ``affiche les textes avec guillemets dans l arbre`` () =
    Assert.Equal("\"Bonjour!\"", valeurEnTexte (ValueText "Bonjour!"))

/// Vérifie la représentation des listes d'entiers et des listes imbriquées,
/// en conservant les parenthèses de chaque niveau et l'ordre des valeurs.
[<Fact>]
let ``affiche les listes et sous listes`` () =
    let value = ValueList [ValueInt 1; ValueList [ValueInt 2; ValueInt 3]]
    Assert.Equal("(1 (2 3))", valeurEnTexte value)

/// Vérifie que les valeurs booléennes, nil et les noms de fonctions ont
/// une présentation explicite et lisible dans un arbre d'appel.
[<Fact>]
let ``affiche t nil et les fonctions`` () =
    Assert.Equal("t", valeurEnTexte ValueT)
    Assert.Equal("nil", valeurEnTexte ValueNil)
    Assert.Equal("+", valeurEnTexte (ValueFunction "+"))

/// Vérifie que les arguments nommés sont présentés avec leurs valeurs
/// séparées par des virgules, dans l'ordre enregistré par l'interpréteur.
[<Fact>]
let ``formate une liste d arguments`` () =
    Assert.Equal("x = 2, y = \"texte\"",
                 argumentsEnTexte ["x", ValueInt 2; "y", ValueText "texte"])

/// Vérifie qu'une liste vide d'arguments ne laisse pas de ponctuation
/// parasite dans les lignes des fonctions sans paramètre.
[<Fact>]
let ``formate une liste vide d arguments`` () =
    Assert.Equal("", argumentsEnTexte [])

/// Vérifie que la ligne d'un appel expose son nom, ses arguments et son
/// résultat sous la forme attendue dans les exemples d'arbre d'appel.
[<Fact>]
let ``formate une ligne d appel avec arguments`` () =
    let node = { Name = "double"; Args = ["x", ValueInt 2]; Return = ValueInt 4; Children = [] }
    Assert.Equal("double : x = 2; retour = 4", ligneDeLAppel node)

/// Vérifie qu'un appel sans argument conserve le nom et la valeur de
/// retour sans insérer un champ d'arguments vide.
[<Fact>]
let ``formate une ligne sans arguments`` () =
    let node = { Name = "f"; Args = []; Return = ValueNil; Children = [] }
    Assert.Equal("f : retour = nil", ligneDeLAppel node)

/// Vérifie que les appels enfants sont indentés de quatre espaces de plus
/// que leur parent et que leur ordre d'exécution est conservé à l'affichage.
[<Fact>]
let ``indente les niveaux de l arbre`` () =
    let leaf = { Name = "+"; Args = ["p1", ValueInt 2; "p2", ValueInt 2];
                 Return = ValueInt 4; Children = [] }
    let root = { Name = "double"; Args = ["x", ValueInt 2];
                 Return = ValueInt 4; Children = [leaf] }
    let output = captureConsole (fun () -> afficherArbre [root]) |> normalizeNewlines
    Assert.Equal("double : x = 2; retour = 4\n    + : p1 = 2, p2 = 2; retour = 4\n", output)

/// Vérifie qu'un arbre sans racine n'imprime aucun texte ni ligne vide,
/// ce qui évite les faux appels dans un programme qui ne fait que déclarer.
[<Fact>]
let ``arbre vide ne produit aucune sortie`` () =
    Assert.Equal("", captureConsole (fun () -> afficherArbre []))

/// Vérifie qu'une suite de racines est affichée sur des lignes distinctes,
/// sans indentation supplémentaire au premier niveau.
[<Fact>]
let ``affiche plusieurs appels racines`` () =
    let rootA = { Name = "a"; Args = []; Return = ValueInt 1; Children = [] }
    let rootB = { Name = "b"; Args = []; Return = ValueInt 2; Children = [] }
    let output = captureConsole (fun () -> afficherArbre [rootA; rootB]) |> normalizeNewlines
    Assert.Equal("a : retour = 1\nb : retour = 2\n", output)

/// Vérifie que printf écrit les valeurs sans saut de ligne implicite.
/// Deux impressions successives doivent se suivre sur la même ligne.
[<Fact>]
let ``printf n ajoute pas de saut de ligne`` () =
    let output = captureConsole (fun () -> run "(printf \"Bonjour\") (printf \"!\")" |> ignore)
    Assert.Equal("Bonjour!", output)

/// Vérifie que printfn ajoute exactement un saut de ligne après chaque
/// affichage, conformément à l'exemple fourni dans l'énoncé.
[<Fact>]
let ``printfn termine chaque impression par une ligne`` () =
    let output = captureConsole (fun () -> run "(printfn \"Hello\") (printfn \"World!\")" |> ignore)
    Assert.Equal("Hello\nWorld!\n", normalizeNewlines output)

/// Vérifie que les listes sont présentées sous forme de parenthèses avec
/// un espace entre les éléments lors d'un appel à printfn.
[<Fact>]
let ``printfn formate les listes`` () =
    let output = captureConsole (fun () -> run "(printfn (list 1 2 3))" |> ignore)
    Assert.Equal("(1 2 3)\n", normalizeNewlines output)

/// Vérifie que la sortie utilisateur et la trace d'appels sont deux actions
/// distinctes : interpret seul n'imprime pas automatiquement l'arbre.
[<Fact>]
let ``interpret n imprime pas automatiquement l arbre`` () =
    let output = captureConsole (fun () -> run "(+ 2 3)" |> ignore)
    Assert.Equal("", output)

/// Vérifie qu'une ligne d'appel de printfn représente correctement une
/// chaîne en guillemets et le retour nil de cette fonction d'affichage.
[<Fact>]
let ``arbre affiche les arguments texte et le retour nil`` () =
    let vm = newVirtualMachine ()
    captureConsole (fun () -> interpret (ast "(printfn \"Bonjour\")") vm) |> ignore
    let output = captureConsole (fun () -> afficherArbre (callTree vm)) |> normalizeNewlines
    Assert.Equal("printfn : p = \"Bonjour\"; retour = nil\n", output)
