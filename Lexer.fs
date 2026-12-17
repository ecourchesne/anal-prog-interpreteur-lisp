// copié du projet PseudoForth du github du cours
// mais modifié pour fonctionner avec ce projet
module Lexer

open System
open Combinators

type Token = Integer of int
           | Ident of string
           | Text of string
           | OpenParen 
           | CloseParen

// Parser qui valide que le prochain caractère fait partie de la liste fournie.
let chars (list: char list) : Parser<char, char> =
    one (fun c -> List.contains c list)

// Parser qui valide que le prochain mot correspond au mot fourni.
let word (string: String) : Parser<char, char> =
    Seq.map (fun e -> chars [e]) string
    |> Seq.reduce bind

// Converti une séquence de caractère en Token de type Integer.
let convertToInt (seq: char seq) : Token seq =
    let string = Seq.toArray seq |> String
    [Int32.Parse string |> Integer]

let convertToIdent seq : Token seq =
    let string = Seq.toArray seq |> String
    [Ident string]

let convertToText seq : Token seq =
    let string = Seq.toArray seq |> String
    [Text string]

let convertToParen (seq: char seq): Token seq =
    match Seq.head seq with
    | '(' -> [OpenParen]
    | _ -> [CloseParen]

let paren = chars ['('; ')'] |> convert convertToParen

// Définition du lexique du langage :
let digit = chars ['0'..'9']
let spaces = chars [' '; '\r'; '\n'; '\t'] >>= many (chars [' '; '\r'; '\n'; '\t'])
let integer = digit >>= (many digit) |> convert convertToInt
let alpha = List.reduce List.append [['A'..'Z'];['a'..'z'];['+';'-';'*';'/';'_';':';'?';'<';'>';'=']]
            |> chars
let alphanum = either [alpha; digit]
let ident = alpha >>= many alphanum |> convert convertToIdent
let text = chars ['"'] >>. until (chars ['"']) |> convert convertToText
let skipSpaces = skip spaces

// Parser lexical combinant tous les parsers définis.
let lex = either [text; integer; ident; paren; skipSpaces]
          |> many
          >> unwrap

// Erreur d'un programme PseudoLisp : numéro de ligne (1 = première ligne) + message.
exception ErreurPseudoLisp of int * string

// Comme lex, mais chaque token est accompagné du numéro de ligne où il commence.
let lexAvecLignes (source: string) : (Token * int) list =
    // numéro de ligne pour chaque position du texte
    let lignes = Array.zeroCreate<int> (source.Length + 1)
    let mutable ligne = 1
    for i in 0 .. source.Length - 1 do
        lignes.[i] <- ligne
        if source.[i] = '\n' then ligne <- ligne + 1
    lignes.[source.Length] <- ligne

    let jeton = either [text; integer; ident; paren; skipSpaces]

    let rec boucle acc (flux: Streams.Stream<char>) =
        if flux.Index >= source.Length then
            List.rev acc
        else
            let ligneDebut = lignes.[flux.Index]
            let resultat =
                try jeton flux
                with _ -> raise (ErreurPseudoLisp (ligneDebut, "Texte entre guillemets non terminé."))
            match resultat with
            | Ok (tokens, suivant) ->
                let nouveaux = tokens |> Seq.map (fun t -> (t, ligneDebut)) |> Seq.toList
                boucle (List.rev nouveaux @ acc) suivant
            | Error ->
                raise (ErreurPseudoLisp (ligneDebut, sprintf "Caractère invalide : '%c'." source.[flux.Index]))

    boucle [] (Streams.stream source)
