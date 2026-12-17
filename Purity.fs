module Purity

open System
open System.Collections.Generic
open Semantic

// Résultat de l'analyse d'une fonction déclarée avec defun.
type Purete = { NomFonction: string
                EstPure: bool
                Raisons: string list }   // pourquoi elle est impure (vide si pure)

let private fonctionsAffichage = set [ "printf"; "printfn" ]
let private fonctionsPures = set [ "+"; "-"; "*"; "/"; "<"; ">"; "<="; ">="; "="; "/="; "list"; "map"; "reduce" ]

// Toutes les déclarations defun du programme (même imbriquées), dans l'ordre.
let rec private collecter (instruction: Instruction) : DefunType list =
    match instruction with
    | Defun defun -> defun :: List.collect collecter defun.Body
    | Let (_, expr)
    | Set (_, expr) -> collecter expr
    | If (cond, alors, sinon) -> collecter cond @ collecter alors @ collecter sinon
    | When (cond, corps) -> collecter cond @ List.collect collecter corps
    | Call (_, args) -> List.collect collecter args
    | Located (_, interne) -> collecter interne
    | Scalar _
    | Variable _ -> []

// Si une fonction est redéclarée, la dernière définition gagne (comme à l'exécution).
let private dedoublonner (defuns: DefunType list) : DefunType list =
    let dernieres = defuns |> List.fold (fun m d -> Map.add d.FunctionName d m) Map.empty
    defuns
    |> List.map (fun d -> d.FunctionName)
    |> List.distinct
    |> List.map (fun nom -> Map.find nom dernieres)

// Effets de bord directs d'une fonction + les fonctions déclarées qu'elle appelle ou référence.
let private analyserDirect (declarees: Set<string>) (defun: DefunType) : string list * string list =
    // variables locales : paramètres + tous les let du corps
    let locales = HashSet<string>(defun.Parameters)
    let rec reperer (instruction: Instruction) : unit =
        match instruction with
        | Let (nom, expr) ->
            locales.Add nom |> ignore
            reperer expr
        | Set (_, expr) -> reperer expr
        | If (cond, alors, sinon) ->
            reperer cond
            reperer alors
            reperer sinon
        | When (cond, corps) ->
            reperer cond
            List.iter reperer corps
        | Call (_, args) -> List.iter reperer args
        | Located (_, interne) -> reperer interne
        | Defun _
        | Scalar _
        | Variable _ -> ()
    List.iter reperer defun.Body

    let effets = ResizeArray<string>()
    let appelees = ResizeArray<string>()

    let rec visiter (instruction: Instruction) : unit =
        match instruction with
        | Scalar _ -> ()
        | Variable nom ->
            if nom = "t" || nom = "nil" || locales.Contains nom then ()
            elif declarees.Contains nom then appelees.Add nom
            elif fonctionsAffichage.Contains nom then effets.Add (sprintf "utilise %s (affichage)" nom)
            elif fonctionsPures.Contains nom then ()
            else effets.Add (sprintf "lit la variable globale %s" nom)
        | Call (nom, args) ->
            List.iter visiter args
            if fonctionsAffichage.Contains nom then effets.Add (sprintf "appelle %s (affichage)" nom)
            elif declarees.Contains nom && not (locales.Contains nom) then appelees.Add nom
        | Let (_, expr) -> visiter expr
        | Set (nom, expr) ->
            visiter expr
            if not (locales.Contains nom) then effets.Add (sprintf "modifie la variable globale %s" nom)
        | If (cond, alors, sinon) ->
            visiter cond
            visiter alors
            visiter sinon
        | When (cond, corps) ->
            visiter cond
            List.iter visiter corps
        | Located (_, interne) -> visiter interne
        | Defun _ -> ()
    List.iter visiter defun.Body

    List.ofSeq (Seq.distinct effets), List.ofSeq (Seq.distinct appelees)

// Une fonction est pure si elle n'affiche rien, ne lit ni ne modifie de variable globale
// et n'appelle que des fonctions pures (la récursion est donc permise).
let analyserPurete (ast: Instruction list) : Purete list =
    let defuns = ast |> List.collect collecter |> dedoublonner
    let declarees = defuns |> List.map (fun d -> d.FunctionName) |> Set.ofList
    let directs = defuns |> List.map (fun d -> d.FunctionName, analyserDirect declarees d)

    let impures = Dictionary<string, string list>()
    for (nom, (effets, _)) in directs do
        if not (List.isEmpty effets) then impures.[nom] <- effets

    // propagation : appeler une fonction impure rend impur, jusqu'à ce que plus rien ne change
    let mutable change = true
    while change do
        change <- false
        for (nom, (_, appelees)) in directs do
            if not (impures.ContainsKey nom) then
                match appelees |> List.tryFind (fun a -> impures.ContainsKey a) with
                | Some cible ->
                    impures.[nom] <- [ sprintf "appelle la fonction impure %s" cible ]
                    change <- true
                | None -> ()

    directs
    |> List.map (fun (nom, _) ->
        match impures.TryGetValue nom with
        | true, raisons -> { NomFonction = nom; EstPure = false; Raisons = raisons }
        | _ -> { NomFonction = nom; EstPure = true; Raisons = [] })

// Affiche une ligne par fonction : "double : pure" ou "f : impure (raison; raison)".
let afficherPurete (resultats: Purete list) : unit =
    if List.isEmpty resultats then
        printfn "Aucune fonction déclarée."
    else
        for r in resultats do
            if r.EstPure then printfn "%s : pure" r.NomFonction
            else printfn "%s : impure (%s)" r.NomFonction (String.concat "; " r.Raisons)
