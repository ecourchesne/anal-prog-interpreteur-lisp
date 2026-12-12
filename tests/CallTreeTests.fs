module CallTreeTests

open Xunit
open Interpreter
open TestHelpers

/// Vérifie qu'une nouvelle machine commence avec un arbre vide, car aucun
/// appel n'a encore été exécuté ni enregistré par l'interpréteur.
[<Fact>]
let ``une nouvelle machine possede un arbre vide`` () =
    Assert.Empty(callTree (newVirtualMachine ()))

/// Vérifie qu'une opération isolée est enregistrée avec son nom, les
/// arguments numérotés et sa valeur de retour, sans enfant supplémentaire.
[<Fact>]
let ``enregistre un appel simple avec arguments et retour`` () =
    let vm = run "(+ 2 3)"
    match callTree vm with
    | [node] ->
        Assert.Equal("+", node.Name)
        Assert.Equal<(string * Value) list>(["p1", ValueInt 2; "p2", ValueInt 3], node.Args)
        Assert.Equal<Value>(ValueInt 5, node.Return)
        Assert.Empty(node.Children)
    | other -> failwithf "Un seul appel attendu : %A" other

/// Vérifie que l'évaluation d'un argument contenant un appel est enregistrée
/// comme premier appel racine, avant l'appel qui utilise son résultat.
[<Fact>]
let ``enregistre les arguments imbriques avant l appel externe`` () =
    let vm = run "(+ 2 (* 3 4))"
    match callTree vm with
    | [multiplication; addition] ->
        Assert.Equal("*", multiplication.Name)
        Assert.Equal<Value>(ValueInt 12, multiplication.Return)
        Assert.Equal("+", addition.Name)
        Assert.Equal<(string * Value) list>(["p1", ValueInt 2; "p2", ValueInt 12], addition.Args)
        Assert.Equal<Value>(ValueInt 14, addition.Return)
    | other -> failwithf "Deux appels racines attendus : %A" other

/// Vérifie qu'un appel effectué à l'intérieur d'une fonction utilisateur
/// devient son enfant et que les paramètres gardent leurs noms déclarés.
[<Fact>]
let ``imbrique les appels dans une fonction utilisateur`` () =
    let vm = run "(defun double (x) (+ x x)) (double 12)"
    match callTree vm with
    | [node] ->
        Assert.Equal("double", node.Name)
        Assert.Equal<(string * Value) list>(["x", ValueInt 12], node.Args)
        Assert.Equal<Value>(ValueInt 24, node.Return)
        match node.Children with
        | [child] ->
            Assert.Equal("+", child.Name)
            Assert.Equal<Value>(ValueInt 24, child.Return)
        | other -> failwithf "Une addition enfant attendue : %A" other
    | other -> failwithf "Une fonction racine attendue : %A" other

/// Vérifie que deux appels imbriqués issus de quadruple sont conservés dans
/// l'ordre réel d'exécution, chacun avec son propre résultat.
[<Fact>]
let ``quadruple enregistre ses deux appels a double`` () =
    let source = "(defun double (x) (+ x x)) (defun quadruple (x) (double (double x))) (quadruple 6)"
    let vm = run source
    match callTree vm with
    | [quadruple] ->
        Assert.Equal("quadruple", quadruple.Name)
        Assert.Equal<Value>(ValueInt 24, quadruple.Return)
        Assert.Equal<string list>(["double"; "double"], quadruple.Children |> List.map (fun n -> n.Name))
        Assert.Equal<Value list>([ValueInt 12; ValueInt 24], quadruple.Children |> List.map (fun n -> n.Return))
        Assert.True(quadruple.Children |> List.forall (fun n -> n.Children.Length = 1))
    | other -> failwithf "Une fonction quadruple attendue : %A" other

/// Vérifie que let, set, if et when ne créent aucun nœud d'appel : seules
/// les fonctions effectivement exécutées doivent figurer dans l'arbre.
[<Fact>]
let ``ignore les constructions de controle dans l arbre`` () =
    let vm = run "(let x 1) (set x 2) (if t (+ x 1) (+ x 100)) (when nil (list 9))"
    Assert.Equal<string list>(["+"], callTree vm |> List.map (fun n -> n.Name))

/// Vérifie qu'un branchement conditionnel non emprunté n'ajoute aucun
/// appel fictif à l'arbre, même si son code contient une fonction.
[<Fact>]
let ``n enregistre pas un appel de branche ignoree`` () =
    let vm = run "(if nil (list 99) (+ 2 3))"
    Assert.Equal<string list>(["+"], callTree vm |> List.map (fun n -> n.Name))

/// Vérifie qu'un appel à list contient un argument de type liste complète
/// et retourne cette même liste, comme dans les exemples de l'énoncé.
[<Fact>]
let ``list contient son argument liste dans l arbre`` () =
    let vm = run "(list 2 3 4)"
    let node = callTree vm |> List.exactlyOne
    let expected = ValueList [ValueInt 2; ValueInt 3; ValueInt 4]
    Assert.Equal<(string * Value) list>(["p", expected], node.Args)
    Assert.Equal<Value>(expected, node.Return)

/// Vérifie que map contient les noms d'arguments fn et liste et conserve
/// chaque appel appliqué comme enfant du nœud map.
[<Fact>]
let ``map contient les appels aux elements de la liste`` () =
    let vm = run "(defun double (x) (+ x x)) (map double (list 1 2 3))"
    match callTree vm with
    | [listNode; mapNode] ->
        Assert.Equal("list", listNode.Name)
        Assert.Equal("map", mapNode.Name)
        Assert.Equal<(string * Value) list>(["fn", ValueFunction "double";
                                             "liste", ValueList [ValueInt 1; ValueInt 2; ValueInt 3]], mapNode.Args)
        Assert.Equal<string list>(["double"; "double"; "double"], mapNode.Children |> List.map (fun n -> n.Name))
        Assert.Equal<Value list>([ValueInt 2; ValueInt 4; ValueInt 6], mapNode.Children |> List.map (fun n -> n.Return))
        Assert.True(mapNode.Children |> List.forall (fun n -> n.Children.Length = 1))
    | other -> failwithf "list puis map attendus : %A" other

/// Vérifie que reduce conserve ses opérations partielles en ordre : la
/// somme intermédiaire est réutilisée dans l'appel suivant de l'accumulation.
[<Fact>]
let ``reduce conserve les calculs intermediaires`` () =
    let vm = run "(reduce + (list 2 3 4))"
    match callTree vm with
    | [_; reduction] ->
        Assert.Equal("reduce", reduction.Name)
        Assert.Equal<Value>(ValueInt 9, reduction.Return)
        match reduction.Children with
        | [first; second] ->
            Assert.Equal<(string * Value) list>(["p1", ValueInt 2; "p2", ValueInt 3], first.Args)
            Assert.Equal<Value>(ValueInt 5, first.Return)
            Assert.Equal<(string * Value) list>(["p1", ValueInt 5; "p2", ValueInt 4], second.Args)
            Assert.Equal<Value>(ValueInt 9, second.Return)
        | other -> failwithf "Deux additions attendues : %A" other
    | other -> failwithf "list puis reduce attendus : %A" other

/// Vérifie que printfn est représenté par un appel avec un paramètre p et
/// une valeur de retour nil, bien que l'effet principal soit l'affichage.
[<Fact>]
let ``printfn est enregistre avec un retour nil`` () =
    let vm = newVirtualMachine ()
    let output = captureConsole (fun () -> interpret (ast "(printfn \"Bonjour\")") vm)
    Assert.Equal("Bonjour" + System.Environment.NewLine, output)
    let node = callTree vm |> List.exactlyOne
    Assert.Equal("printfn", node.Name)
    Assert.Equal<(string * Value) list>(["p", ValueText "Bonjour"], node.Args)
    Assert.Equal<Value>(ValueNil, node.Return)

/// Vérifie que les appels récursifs forment une chaîne imbriquée de nœuds
/// et qu'ils aboutissent tous à un retour sans perdre leur hiérarchie.
[<Fact>]
let ``recursion cree des niveaux d appels`` () =
    let source = "(defun count (n) (if (<= n 1) 1 (count (- n 1)))) (count 3)"
    let vm = run source
    let root = callTree vm |> List.exactlyOne
    Assert.Equal("count", root.Name)
    Assert.Equal<Value>(ValueInt 1, root.Return)
    // La fonction count est appelée avec 3, puis 2, puis 1.
    let rec depths (node: CallNode) =
        node :: (node.Children |> List.filter (fun n -> n.Name = "count") |> List.collect depths)
    Assert.Equal(3, depths root |> List.length)

/// Vérifie que les appels racines successifs conservent leur ordre source,
/// ce qui est essentiel pour lire la trace d'un programme complet.
[<Fact>]
let ``respecte l ordre des appels racines`` () =
    let vm = run "(list 1) (+ 2 3) (* 4 5)"
    Assert.Equal<string list>(["list"; "+"; "*"], callTree vm |> List.map (fun n -> n.Name))
