open Streams
open Lexer
open Semantic
open Interpreter

let args = System.Environment.GetCommandLineArgs ()
let path = if args.Length > 1 then args[1] else "exemple1.txt"

let ast = stream (System.IO.File.ReadAllText path) |> lex |> generateAst
let vm = newVirtualMachine ()
interpret ast vm


// Affichage temporaire de l'arbre d'appel
printfn "%A" (callTree vm)