module PlantUml

open System
open Semantic

// Représentation statique d'une fonction déclarée pour le diagramme UML.
type FonctionUml = {
    Nom: string
    Parametres: string list
    VariablesLocales: string list
}

// Lien de couplage statique entre deux fonctions déclarées.
type AssociationUml = {
    Source: string
    Cible: string
}

// Modèle complet extrait d'un programme PseudoLisp.
type ModelePlantUml = {
    Fonctions: FonctionUml list
    Associations: AssociationUml list
}

let private motsClesPlantUml =
    set [
        "abstract"; "actor"; "agent"; "allowmixing"; "annotation"; "artifact"; "as"
        "bottom"; "boundary"; "caption"; "card"; "circle"; "class"; "cloud"
        "collections"; "component"; "control"; "database"; "dataclass"; "diamond"
        "down"; "end"; "entity"; "enum"; "exception"; "extends"; "file"; "folder"
        "footer"; "frame"; "from"; "header"; "hexagon"; "hide"; "implements"
        "interface"; "json"; "label"; "left"; "legend"; "map"; "metaclass"
        "namespace"; "newpage"; "node"; "note"; "object"; "of"; "on"; "package"
        "participant"; "person"; "protocol"; "queue"; "record"; "rectangle"
        "remove"; "restore"; "right"; "scale"; "show"; "skinparam"; "stack"
        "state"; "stereotype"; "storage"; "struct"; "title"; "to"; "together"
        "top"; "up"; "usecase"; "yaml"
    ]

let private estLettreAscii c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
let private estChiffreAscii c = c >= '0' && c <= '9'

let private estIdentifiantSimplePlantUml (nom: string) =
    if String.IsNullOrEmpty nom then
        false
    else
        let premierValide = estLettreAscii nom.[0] || nom.[0] = '_'
        let caracteresValides = nom |> Seq.forall (fun c -> estLettreAscii c || estChiffreAscii c || c = '_')
        premierValide && caracteresValides && not (Set.contains (nom.ToLowerInvariant()) motsClesPlantUml)

// Parcourt l'AST pour collecter toutes les déclarations defun dans leur ordre d'apparition.
let rec private collecterDansInstruction (instruction: Instruction) : DefunType list =
    match instruction with
    | Defun defun -> defun :: collecterDefuns defun.Body
    | Let (_, expr)
    | Set (_, expr) -> collecterDansInstruction expr
    | If (cond, alors, sinon) ->
        collecterDansInstruction cond
        @ collecterDansInstruction alors
        @ collecterDansInstruction sinon
    | When (cond, corps) ->
        collecterDansInstruction cond @ collecterDefuns corps
    | Call (_, args) -> collecterDefuns args
    | Located (_, interne) -> collecterDansInstruction interne
    | Scalar _
    | Variable _ -> []

and private collecterDefuns (instructions: Instruction list) : DefunType list =
    List.collect collecterDansInstruction instructions

// Si une fonction est redéclarée, conserve sa dernière définition tout en gardant l'ordre initial.
let private dedoublonnerDefuns (defuns: DefunType list) : DefunType list =
    let dernieresDefinitions =
        defuns
        |> List.fold (fun etat d -> Map.add d.FunctionName d etat) Map.empty

    defuns
    |> List.map (fun d -> d.FunctionName)
    |> List.distinct
    |> List.map (fun nom -> Map.find nom dernieresDefinitions)

// Extrait les variables locales (let) propres au corps d'une fonction, hors paramètres.
let private extraireVariablesLocales (parametres: Set<string>) (body: Instruction list) : string list =
    let rec visiter instruction =
        match instruction with
        | Let (nom, expr) ->
            let courant = if Set.contains nom parametres then [] else [nom]
            courant @ visiter expr
        | Set (_, expr) -> visiter expr
        | Located (_, interne) -> visiter interne
        | If (cond, alors, sinon) -> visiter cond @ visiter alors @ visiter sinon
        | When (cond, corps) -> visiter cond @ List.collect visiter corps
        | Call (_, args) -> List.collect visiter args
        | Defun _
        | Scalar _
        | Variable _ -> []

    body |> List.collect visiter |> List.distinct


// Extrait les appels directs ou références de fonctions utilisateur dans le corps,
// en tenant compte du masquage par les paramètres et variables locales.
let private extraireAppels (fonctionsDeclarees: Set<string>) (parametres: Set<string>) (body: Instruction list) : string list =
    let rec visiter scopeLocal instruction =
        match instruction with
        | Scalar _ -> [], scopeLocal
        | Variable nom ->
            if Set.contains nom fonctionsDeclarees && not (Set.contains nom scopeLocal) then
                [nom], scopeLocal
            else
                [], scopeLocal
        | Call (nom, args) ->
            let appelDirect = if Set.contains nom fonctionsDeclarees then [nom] else []
            let appelsArgs, nouveauScope = visiterListe scopeLocal args
            appelDirect @ appelsArgs, nouveauScope
        | Let (nom, expr) ->
            let appelsExpr, scopeApresExpr = visiter scopeLocal expr
            appelsExpr, Set.add nom scopeApresExpr
        | Set (_, expr) -> visiter scopeLocal expr
        | If (cond, alors, sinon) ->
            let appelsCond, scopeApresCond = visiter scopeLocal cond
            let appelsAlors, _ = visiter scopeApresCond alors
            let appelsSinon, _ = visiter scopeApresCond sinon
            appelsCond @ appelsAlors @ appelsSinon, scopeApresCond
        | When (cond, corps) ->
            let appelsCond, scopeApresCond = visiter scopeLocal cond
            let appelsCorps, _ = visiterListe scopeApresCond corps
            appelsCond @ appelsCorps, scopeApresCond
        | Defun _ -> [], scopeLocal
        | Located (_, interne) -> visiter scopeLocal interne

    and visiterListe scope instructions =
        instructions
        |> List.fold
            (fun (accAppels, scopeCourant) instr ->
                let appels, nouveauScope = visiter scopeCourant instr
                accAppels @ appels, nouveauScope)
            ([], scope)

    visiterListe parametres body |> fst |> List.distinct

// Analyse statiquement l'AST pour en extraire les classes UML et leurs associations.
let analyserAst (ast: Instruction list) : ModelePlantUml =
    let defuns = ast |> collecterDefuns |> dedoublonnerDefuns
    let fonctionsDeclarees = defuns |> List.map (fun d -> d.FunctionName) |> Set.ofList

    let resultats =
        defuns
        |> List.map (fun defun ->
            let parametres = List.distinct defun.Parameters
            let ensembleParams = Set.ofList parametres
            let locales = extraireVariablesLocales ensembleParams defun.Body
            let appels = extraireAppels fonctionsDeclarees ensembleParams defun.Body

            let fonction = {
                Nom = defun.FunctionName
                Parametres = parametres
                VariablesLocales = locales
            }

            let associations =
                appels
                |> List.map (fun cible -> { Source = defun.FunctionName; Cible = cible })

            fonction, associations)

    {
        Fonctions = resultats |> List.map fst
        Associations = resultats |> List.collect snd
    }

// Protège entre guillemets les noms contenant des caractères spéciaux ou des mots-clés PlantUML.
let formaterNomClasse (nom: string) : string =
    if estIdentifiantSimplePlantUml nom then
        nom
    else
        sprintf "\"%s\"" (nom.Replace("\"", "\\\""))

// Formate une fonction en bloc de classe PlantUML avec ses paramètres et variables locales.
let formaterClasse (fonction: FonctionUml) : string =
    let entete = sprintf "class %s {" (formaterNomClasse fonction.Nom)
    let lignesParams = fonction.Parametres |> List.map (fun p -> sprintf "  %s: param" p)
    let lignesLocales = fonction.VariablesLocales |> List.map (fun v -> sprintf "  %s: local" v)
    let lignes = [entete] @ lignesParams @ lignesLocales @ ["}"]
    String.concat "\n" lignes

// Formate un lien de couplage entre deux fonctions déclarées.
let formaterAssociation (association: AssociationUml) : string =
    sprintf "%s -> %s" (formaterNomClasse association.Source) (formaterNomClasse association.Cible)

// Génère le diagramme PlantUML complet depuis un modèle déjà analysé.
let genererDepuisModele (modele: ModelePlantUml) : string =
    if List.isEmpty modele.Fonctions then
        ""
    else
        let classes = modele.Fonctions |> List.map formaterClasse
        let associations = modele.Associations |> List.map formaterAssociation
        let sections =
            if List.isEmpty associations then classes
            else classes @ [String.concat "\n" associations]
        "@startuml\n" + String.concat "\n\n" sections + "\n@enduml"

// Génère le texte PlantUML directement à partir d'un AST PseudoLisp.
let genererPlantUml (ast: Instruction list) : string =
    ast |> analyserAst |> genererDepuisModele

// Affiche le diagramme PlantUML à la console s'il contient au moins une fonction déclarée.
let afficherPlantUml (ast: Instruction list) : unit =
    let contenu = genererPlantUml ast
    if not (String.IsNullOrEmpty contenu) then
        printfn "%s" contenu
