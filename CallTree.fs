module CallTree
open Interpreter

// L'arbre d'appel est déjà monté par Interpreter.fs (les CallNode).
// valeur -> texte pour l'arbre, pareil comme valueToText mais avec le texte entre guillemets
let rec valeurEnTexte valeur =
    match valeur with
    | ValueText texte -> "\"" + texte + "\""        // "Hello" au lieu de Hello, comme ça on voit que c'est du texte
    | ValueList liste ->
        let elements = List.map valeurEnTexte liste
        "(" + String.concat " " elements + ")"      // ça donne (1 2 3)
    | _ -> valueToText valeur


// on fait le bout des arguments : "x = 2, y = 3"
let argumentsEnTexte (arguments: (string * Value) list) =
    let morceaux = List.map (fun (nom, valeur) -> nom + " = " + valeurEnTexte valeur) arguments
    String.concat ", " morceaux


// on monte la ligne au complèt : "double : x = 2; retour = 4"
let ligneDeLAppel (appel: CallNode) =
    let retour = valeurEnTexte appel.Return
    if List.isEmpty appel.Args then
        appel.Name + " : retour = " + retour
    else
        appel.Name + " : " + argumentsEnTexte appel.Args + "; retour = " + retour


// on affiche un appel pis ses enfants, profondeur = l'étage dans l'arbre (0 = collé à gauche)
let rec afficherAppel profondeur (appel: CallNode) =
    let decalage = String.replicate (4 * profondeur) " "
    printfn "%s%s" decalage (ligneDeLAppel appel)

    for enfant in appel.Children do
        afficherAppel (profondeur + 1) enfant


// on affiche tout l'arbre : chaque appel du haut (une racine) avec tout ce qu'il y a en dessous
let afficherArbre (racines: CallNode list) =
    for racine in racines do
        afficherAppel 0 racine
