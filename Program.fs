open System
open System.IO
open Streams
open Lexer
open Semantic
open Interpreter
open CallTree
open PlantUml
open Purity
open Png

let args = Environment.GetCommandLineArgs ()
let options = args |> Array.skip 1 |> Array.filter (fun a -> a.StartsWith "--")
let fichiers = args |> Array.skip 1 |> Array.filter (fun a -> not (a.StartsWith "--"))
let path = if fichiers.Length > 0 then fichiers[0] else "exemple1.txt"
let genererImage = not (Array.contains "--sans-png" options)

try
    // lexAvecLignes + generateAstAvecLignes : les erreurs indiquent la ligne fautive
    let ast = File.ReadAllText path |> lexAvecLignes |> generateAstAvecLignes
    let vm = newVirtualMachine ()
    interpret ast vm

    printfn "\n--- PlantUML ---"
    let plantUml = genererPlantUml ast
    if String.IsNullOrEmpty plantUml then
        printfn "Vide (aucune fonction déclarée)"
    else
        printfn "%s" plantUml
    printfn "--- Fin du PlantUML ---"

    // PNG du diagramme (bonus) : diagramme.puml + diagramme.png dans le dossier courant
    if genererImage && not (String.IsNullOrEmpty plantUml) then
        match genererPng plantUml "diagramme.puml" with
        | Some png -> printfn "PNG généré : %s" (Path.GetFullPath png)
        | None -> printfn "PNG non généré (ni plantuml, ni plantuml.jar, ni accès Internet). Le fichier diagramme.puml est quand même créé."

    // l'arbre d'appel, après la sortie du programme
    printfn "\n--- Arbre d'appel ---"
    afficherArbre (callTree vm)
    printfn "--- Fin de l'arbre d'appel ---"

    // détection des fonctions pures (bonus)
    printfn "\n--- Fonctions pures ---"
    afficherPurete (analyserPurete ast)
    printfn "--- Fin des fonctions pures ---"
with
| ErreurPseudoLisp (ligne, message) ->
    eprintfn "Erreur à la ligne %i : %s" ligne message
    exit 1
| ex ->
    eprintfn "Erreur : %s" ex.Message
    exit 1
