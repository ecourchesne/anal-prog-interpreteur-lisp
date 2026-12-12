module AstTests

open System
open Xunit
open Lexer
open Semantic
open TestHelpers

/// Vérifie que chaque constante entière ou textuelle est convertie en
/// instruction Scalar du type correspondant, sans perdre sa valeur.
[<Fact>]
let ``genere les constantes scalaires`` () =
    Assert.Equal<Instruction list>([Scalar (ScalarInt 42); Scalar (ScalarText "salut")],
                                   ast "42 \"salut\"")

/// Vérifie qu'un identificateur isolé est une référence de variable et non
/// un appel de fonction; l'interpréteur résoudra son nom plus tard.
[<Fact>]
let ``genere une reference de variable`` () =
    Assert.Equal<Instruction list>([Variable "prix"], ast "prix")

/// Vérifie que l'opérateur et les arguments sont conservés dans un Call,
/// avec une instruction distincte pour chaque argument.
[<Fact>]
let ``genere un appel simple`` () =
    let expected = [Call ("+", [Scalar (ScalarInt 2); Scalar (ScalarInt 3)])]
    Assert.Equal<Instruction list>(expected, ast "(+ 2 3)")

/// Vérifie que les arguments contenant des appels supplémentaires sont
/// représentés par des sous-arbres plutôt que mis à plat.
[<Fact>]
let ``conserve les appels imbriques`` () =
    let expected = [Call ("+", [Scalar (ScalarInt 2);
                                Call ("*", [Scalar (ScalarInt 3); Scalar (ScalarInt 4)])])]
    Assert.Equal<Instruction list>(expected, ast "(+ 2 (* 3 4))")

/// Vérifie que let conserve le nom à créer et l'expression à évaluer,
/// y compris lorsque celle-ci correspond à un autre appel.
[<Fact>]
let ``genere une declaration let imbriquee`` () =
    let expected = [Let ("x", Call ("+", [Scalar (ScalarInt 2); Scalar (ScalarInt 3)]))]
    Assert.Equal<Instruction list>(expected, ast "(let x (+ 2 3))")

/// Vérifie que set se distingue de let dans l'AST : l'interpréteur doit
/// ensuite mettre à jour une variable existante au lieu de la déclarer.
[<Fact>]
let ``genere une affectation set`` () =
    Assert.Equal<Instruction list>([Set ("x", Scalar (ScalarInt 20))], ast "(set x 20)")

/// Vérifie que if conserve les trois parties distinctes (condition,
/// branche vraie et branche fausse) dans l'ordre de l'expression d'origine.
[<Fact>]
let ``genere un if avec else`` () =
    let expected = [If (Variable "t", Scalar (ScalarInt 1), Scalar (ScalarInt 0))]
    Assert.Equal<Instruction list>(expected, ast "(if t 1 0)")

/// Vérifie que la forme de if sans branche else produit une référence à nil,
/// que l'interpréteur pourra retourner si la condition est fausse.
[<Fact>]
let ``genere un if sans else`` () =
    let expected = [If (Variable "t", Scalar (ScalarInt 1), Variable "nil")]
    Assert.Equal<Instruction list>(expected, ast "(if t 1)")

/// Vérifie que when conserve l'ensemble des instructions de son corps,
/// ce qui permet de les exécuter séquentiellement si la condition est vraie.
[<Fact>]
let ``genere un when avec plusieurs instructions`` () =
    let expected = [When (Variable "t", [Let ("x", Scalar (ScalarInt 1));
                                        Set ("x", Scalar (ScalarInt 2))])]
    Assert.Equal<Instruction list>(expected, ast "(when t (let x 1) (set x 2))")

/// Vérifie que defun conserve exactement le nom, les paramètres déclarés
/// et la séquence d'instructions formant le corps de la fonction.
[<Fact>]
let ``genere une definition de fonction`` () =
    match ast "(defun addition (x y) (+ x y))" with
    | [Defun defun] ->
        Assert.Equal("addition", defun.FunctionName)
        Assert.Equal<string list>(["x"; "y"], defun.Parameters)
        Assert.Equal<Instruction list>([Call ("+", [Variable "x"; Variable "y"])], defun.Body)
    | other -> failwithf "Définition attendue, AST obtenu : %A" other

/// Vérifie qu'une fonction à plusieurs instructions conserve celles-ci
/// dans leur ordre source; le résultat de la dernière sera sa valeur de retour.
[<Fact>]
let ``conserve l ordre du corps de fonction`` () =
    match ast "(defun calcul (x) (let y (+ x 1)) (* y 2))" with
    | [Defun defun] ->
        Assert.Equal(2, defun.Body.Length)
        Assert.Equal<Instruction>(Let ("y", Call ("+", [Variable "x"; Scalar (ScalarInt 1)])),
                                  defun.Body.Head)
        Assert.Equal<Instruction>(Call ("*", [Variable "y"; Scalar (ScalarInt 2)]),
                                  defun.Body.Tail.Head)
    | other -> failwithf "Définition attendue, AST obtenu : %A" other

/// Vérifie que plusieurs expressions autonomes sont converties en plusieurs
/// instructions dans le bon ordre, sans suppression ni fusion accidentelle.
[<Fact>]
let ``genere plusieurs instructions dans l ordre`` () =
    let expected = [Let ("x", Scalar (ScalarInt 2));
                    Set ("x", Scalar (ScalarInt 3));
                    Call ("printfn", [Variable "x"])]
    Assert.Equal<Instruction list>(expected, ast "(let x 2) (set x 3) (printfn x)")

/// Vérifie qu'un programme vide ne crée aucune instruction à exécuter.
[<Fact>]
let ``programme vide donne un AST vide`` () =
    Assert.Empty(ast " \n\t ")

/// Vérifie que les noms de paramètres non identificateurs sont rejetés,
/// car un paramètre doit pouvoir être référencé par son nom dans le corps.
[<Fact>]
let ``rejette un parametre de fonction invalide`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> ast "(defun f (12) 1)" |> ignore))
    Assert.Contains("Nom de paramètre invalide", error.Message)

/// Vérifie qu'une liste sans nom de fonction ni construction spéciale
/// ne peut pas devenir une instruction exécutable valide.
[<Fact>]
let ``rejette une expression vide`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> ast "()" |> ignore))
    Assert.Contains("Expression invalide", error.Message)

/// Vérifie que l'AST n'accepte pas une expression dont le premier élément
/// est un entier plutôt qu'un nom d'opération ou un mot-clé.
[<Fact>]
let ``rejette un appel sans identificateur initial`` () =
    Assert.ThrowsAny<Exception>(Action(fun () -> ast "(1 2)" |> ignore)) |> ignore
