module Png

open System
open System.Diagnostics
open System.IO
open System.Net.Http
open System.Text

// Lance un programme externe. Retourne true si il existe et se termine avec le code 0.
let private essayerCommande (programme: string) (arguments: string) : bool =
    try
        let info = ProcessStartInfo(programme, arguments)
        info.RedirectStandardOutput <- true
        info.RedirectStandardError <- true
        info.UseShellExecute <- false
        use processus = Process.Start info
        processus.StandardOutput.ReadToEnd() |> ignore
        processus.StandardError.ReadToEnd() |> ignore
        processus.WaitForExit()
        processus.ExitCode = 0
    with _ -> false

// Dernier recours : le serveur PlantUML public (le texte est envoyé en hexadécimal dans l'URL).
let private genererEnLigne (texte: string) (cheminPng: string) : bool =
    try
        let hex = Encoding.UTF8.GetBytes texte |> Array.map (fun b -> b.ToString("x2")) |> String.concat ""
        use client = new HttpClient()
        client.Timeout <- TimeSpan.FromSeconds 20.0
        let octets = client.GetByteArrayAsync("https://www.plantuml.com/plantuml/png/~h" + hex).Result
        File.WriteAllBytes (cheminPng, octets)
        true
    with _ -> false

// Écrit le .puml puis génère le PNG au même endroit. Essaie dans l'ordre :
//   1. la commande plantuml (si installée)
//   2. java -jar plantuml.jar (si plantuml.jar est dans le dossier courant)
//   3. le serveur PlantUML en ligne
// Retourne le chemin du PNG, ou None si rien n'a marché.
let genererPng (plantUml: string) (cheminPuml: string) : string option =
    File.WriteAllText (cheminPuml, plantUml)
    let cheminPng = Path.ChangeExtension (cheminPuml, ".png")
    if File.Exists cheminPng then File.Delete cheminPng
    let reussi =
        essayerCommande "plantuml" (sprintf "-tpng \"%s\"" cheminPuml)
        || (File.Exists "plantuml.jar" && essayerCommande "java" (sprintf "-jar plantuml.jar -tpng \"%s\"" cheminPuml))
        || genererEnLigne plantUml cheminPng
    if reussi && File.Exists cheminPng then Some cheminPng else None
