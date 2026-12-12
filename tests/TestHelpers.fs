// Fonctions partagées par les tests. Elles utilisent les modules publics du projet
// pour éviter de dupliquer la préparation des programmes PseudoLisp.
module TestHelpers

open System
open System.IO
open Streams
open Lexer
open Semantic
open Interpreter

let tokens source = source |> stream |> lex |> Seq.toList

let ast source = source |> stream |> lex |> generateAst

// Exécute un programme complet dans une machine neuve pour isoler les tests.
let run source =
    let vm = newVirtualMachine ()
    interpret (ast source) vm
    vm

// Évalue les instructions successivement et conserve la dernière valeur.
// L'entrée publique interpret retourne unit; cet utilitaire sert donc aux
// assertions portant sur la valeur d'une expression.
let evaluateLast source =
    let vm = newVirtualMachine ()
    let result = ast source |> List.fold (fun _ instruction -> evaluate instruction vm.Globals vm) ValueNil
    result, vm

// Redirige temporairement la sortie standard pour vérifier printf, printfn
// et l'affichage de l'arbre d'appel sans dépendre de la console de l'ordinateur.
let captureConsole (action: unit -> unit) =
    let original = Console.Out
    use writer = new StringWriter()
    try
        Console.SetOut writer
        action ()
        writer.ToString()
    finally
        Console.SetOut original

let normalizeNewlines (value: string) = value.Replace("\r\n", "\n").Replace("\r", "\n")

// Les exemples officiels sont copiés avec l'assembly de tests afin de pouvoir
// exécuter dotnet test depuis n'importe quel répertoire.
let readExample name =
    File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "JeuxEssai", name))
