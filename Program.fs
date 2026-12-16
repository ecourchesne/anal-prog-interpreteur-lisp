open Streams
open Lexer
open Semantic
open Interpreter
open CallTree
open PlantUml

let args = System.Environment.GetCommandLineArgs ()
let path = if args.Length > 1 then args[1] else "exemple1.txt"

let ast = stream (System.IO.File.ReadAllText path) |> lex |> generateAst
let vm = newVirtualMachine ()
interpret ast vm

printfn "\n--- PlantUML ---"
let plantUml = genererPlantUml ast
if System.String.IsNullOrEmpty plantUml then
    printfn "Vide (aucune fonction déclarée)"
else
    printfn "%s" plantUml
printfn "--- Fin du PlantUML ---"

// l'arbre d'appel, après la sortie du programme
printfn "\n--- Arbre d'appel ---"
afficherArbre (callTree vm)
printfn "--- Fin de l'arbre d'appel ---"
