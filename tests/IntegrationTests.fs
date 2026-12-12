module IntegrationTests

open Xunit
open Interpreter
open TestHelpers

/// Vérifie le premier programme officiel de bout en bout : les fonctions
/// double et quadruple doivent produire les trois lignes 4, 8 et 24.
[<Fact>]
let ``exemple 1 produit les sorties attendues`` () =
    let output = captureConsole (fun () -> run (readExample "exemple1.txt") |> ignore)
    Assert.Equal("4\n8\n24\n", normalizeNewlines output)

/// Vérifie le premier arbre officiel : les deux appels initiaux de double,
/// puis quadruple et trois printfn, doivent être enregistrés dans cet ordre.
[<Fact>]
let ``exemple 1 conserve les fonctions et retours de l arbre`` () =
    let vm = newVirtualMachine ()
    captureConsole (fun () -> interpret (ast (readExample "exemple1.txt")) vm) |> ignore
    let roots = callTree vm
    Assert.Equal<string list>(["double"; "double"; "quadruple"; "printfn"; "printfn"; "printfn"],
                              roots |> List.map (fun n -> n.Name))
    Assert.Equal<Value list>([ValueInt 4; ValueInt 8; ValueInt 24],
                             roots |> List.take 3 |> List.map (fun n -> n.Return))
    Assert.Equal<Value list>([ValueInt 4; ValueInt 8; ValueInt 24],
                             roots |> List.skip 3 |> List.map (fun n -> n.Args.Head |> snd))

/// Vérifie que le deuxième programme officiel calcule 9 en réduisant
/// (2 3 4), sans produire de texte console parce qu'il ne contient pas printf.
[<Fact>]
let ``exemple 2 retourne neuf sans afficher de resultat`` () =
    let source = readExample "exemple2.txt"
    let result, _ = evaluateLast source
    Assert.Equal<Value>(ValueInt 9, result)
    let output = captureConsole (fun () -> run source |> ignore)
    Assert.Equal("", output)

/// Vérifie l'arbre de l'exemple 2 : une création de liste, suivie d'un
/// reduce possédant deux additions enfants aux résultats 5 puis 9.
[<Fact>]
let ``exemple 2 trace les etapes de la reduction`` () =
    let vm = run (readExample "exemple2.txt")
    match callTree vm with
    | [listNode; reduction] ->
        Assert.Equal("list", listNode.Name)
        Assert.Equal("reduce", reduction.Name)
        Assert.Equal<Value>(ValueInt 9, reduction.Return)
        Assert.Equal<Value list>([ValueInt 5; ValueInt 9],
                                 reduction.Children |> List.map (fun n -> n.Return))
    | other -> failwithf "list puis reduce attendus : %A" other

/// Vérifie la valeur de retour 137 de l'exemple 3, qui combine fonctions,
/// conditions, map, division entière et reduce, sans exiger de printf absent.
[<Fact>]
let ``exemple 3 calcule les taxes et retourne 137`` () =
    let result, vm = evaluateLast (readExample "exemple3.txt")
    Assert.Equal<Value>(ValueInt 137, result)
    Assert.True(vm.Functions.ContainsKey "add-taxes")
    Assert.True(vm.Functions.ContainsKey "calculate")

/// Vérifie que l'arbre de l'exemple 3 présente map et reduce dans calculate,
/// et trois appels à add-taxes correspondant aux trois prix d'entrée.
[<Fact>]
let ``exemple 3 conserve la structure map puis reduce`` () =
    let vm = run (readExample "exemple3.txt")
    match callTree vm with
    | [listNode; calculateNode] ->
        Assert.Equal("list", listNode.Name)
        Assert.Equal("calculate", calculateNode.Name)
        Assert.Equal<Value>(ValueInt 137, calculateNode.Return)
        Assert.Equal<(string * Value) list>(
            ["prices", ValueList [ValueInt 100; ValueInt 5; ValueInt 15]; "taxable?", ValueT],
            calculateNode.Args)
        match calculateNode.Children with
        | [mapNode; reduceNode] ->
            Assert.Equal("map", mapNode.Name)
            Assert.Equal("reduce", reduceNode.Name)
            Assert.Equal<string list>(["add-taxes"; "add-taxes"; "add-taxes"],
                                      mapNode.Children |> List.map (fun n -> n.Name))
            Assert.Equal<Value list>([ValueInt 115; ValueInt 5; ValueInt 17],
                                     mapNode.Children |> List.map (fun n -> n.Return))
            Assert.Equal<Value>(ValueInt 137, reduceNode.Return)
            Assert.Equal(2, reduceNode.Children.Length)
        | other -> failwithf "map et reduce attendus : %A" other
    | other -> failwithf "list et calculate attendus : %A" other

/// Vérifie qu'un programme complet qui définit une fonction puis l'appelle
/// passe correctement par lex, generateAst et interpret avant l'affichage.
[<Fact>]
let ``la chaine complete execute un programme independant`` () =
    let source = "(defun triple (x) (* x 3)) (let value (triple 7)) (printfn value)"
    let vm = newVirtualMachine ()
    let output = captureConsole (fun () -> interpret (ast source) vm)
    Assert.Equal("21\n", normalizeNewlines output)
    Assert.Equal<Value>(ValueInt 21, vm.Globals.["value"])
    Assert.Equal<string list>(["triple"; "printfn"], callTree vm |> List.map (fun n -> n.Name))

/// Vérifie qu'une erreur lexicale empêche l'interprétation du programme,
/// plutôt que de laisser exécuter des instructions produites après l'erreur.
[<Fact>]
let ``une erreur lexicale empeche l execution`` () =
    let vm = newVirtualMachine ()
    Assert.ThrowsAny<System.Exception>(System.Action(fun () -> interpret (ast "(let a 1) @") vm)) |> ignore
    Assert.Empty(vm.Globals)

/// Vérifie qu'une parenthèse non fermée interrompt la génération de l'AST
/// avant l'exécution : aucune déclaration partielle ne doit être appliquée.
[<Fact>]
let ``une erreur syntaxique empeche l execution`` () =
    let vm = newVirtualMachine ()
    Assert.ThrowsAny<System.Exception>(System.Action(fun () -> interpret (ast "(let a 1) (+ 2 3") vm)) |> ignore
    Assert.Empty(vm.Globals)
