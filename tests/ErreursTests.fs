module ErreursTests

open Xunit
open Lexer
open Semantic
open Interpreter
open TestHelpers

// Exécute le programme avec numéros de ligne et retourne la ligne de l'erreur levée.
let private ligneDeErreur (source: string) : int =
    try
        let vm = newVirtualMachine ()
        let programme = lexAvecLignes source |> generateAstAvecLignes
        captureConsole (fun () -> interpret programme vm) |> ignore
        failwith "Aucune erreur levée"
    with
    | ErreurPseudoLisp (ligne, _) -> ligne

[<Fact>]
let ``fonction inconnue signale sa ligne`` () =
    Assert.Equal(3, ligneDeErreur "(printfn 1)\n(printfn 2)\n(fonction-inconnue 3)")

[<Fact>]
let ``erreur dans un appel imbriqué signale la ligne de l appel`` () =
    Assert.Equal(3, ligneDeErreur "(defun f (x)\n  (+ x\n     (g x)))\n(f 1)")

[<Fact>]
let ``parenthese manquante signale la ligne de l ouverture`` () =
    Assert.Equal(2, ligneDeErreur "(let a 1)\n(+ 2 3")

[<Fact>]
let ``caractere invalide signale sa ligne`` () =
    Assert.Equal(2, ligneDeErreur "(let a 1)\n(+ 1 @)")

[<Fact>]
let ``un programme valide donne le meme resultat avec les lignes`` () =
    let vm = newVirtualMachine ()
    let programme = lexAvecLignes (readExample "exemple1.txt") |> generateAstAvecLignes
    let sortie = captureConsole (fun () -> interpret programme vm)
    Assert.Equal("4\n8\n24\n", normalizeNewlines sortie)
