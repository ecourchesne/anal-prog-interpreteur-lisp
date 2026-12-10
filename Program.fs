open Streams
open Lexer
open Semantic
open Interpreter
open CallTree

let args = System.Environment.GetCommandLineArgs ()
let path = if args.Length > 1 then args[1] else "exemple1.txt"

let ast = stream (System.IO.File.ReadAllText path) |> lex |> generateAst
let vm = newVirtualMachine ()
interpret ast vm


// l'arbre d'appel, après la sortie du programme
printfn "\n--- Arbre d'appel ---"
afficherArbre (callTree vm)
printfn "--- Fin de l'arbre d'appel ---"
