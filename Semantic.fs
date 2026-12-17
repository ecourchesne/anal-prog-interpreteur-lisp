module Semantic

open Streams
open Lexer

type SExpr = Atom of Token
            | SList of SExpr list
            
// définitions des types
type ScalarType = ScalarInt of int
                | ScalarText of string

type DefunType = { FunctionName: string;
                  Parameters: string list;
                  Body: Instruction list }

and Instruction = Scalar of ScalarType
                | Variable of string
                | Call of string * Instruction list
                | Defun of DefunType
                | Let of string * Instruction
                | Set of string * Instruction
                | If of Instruction * Instruction * Instruction
                | When of Instruction * Instruction list
                | Located of int * Instruction   // instruction + numéro de ligne (pour les messages d'erreur)

// fonctions 
let rec parseSExpr (stream: Stream<Token>) : SExpr * Stream<Token> =
    let token, stream = next stream
    match token with
    | Some OpenParen -> let elements, stream = parseElements [] stream
                        SList elements, stream
    | Some CloseParen -> failwith "Parenthèse fermante inattendue."
    | Some t -> Atom t, stream
    | None -> failwith "Fin du programme inattendue."

and parseElements acc stream =
    match peek stream with
    | Some CloseParen -> List.rev acc, snd (next stream)
    | None -> failwith "Parenthèse fermante manquante."
    | _ -> let element, stream = parseSExpr stream
           parseElements (element :: acc) stream

let paramName sexpr =
    match sexpr with
    | Atom (Ident name) -> name
    | _ -> failwith "Nom de paramètre invalide."

let rec toInstruction sexpr : Instruction =
    match sexpr with
    | Atom (Integer i) -> Scalar (ScalarInt i)
    | Atom (Text t) -> Scalar (ScalarText t)
    | Atom (Ident id) -> Variable id
    | SList (Atom (Ident "defun") :: Atom (Ident name) :: SList parameters :: body) ->
        Defun { FunctionName = name
                Parameters = List.map paramName parameters
                Body = List.map toInstruction body }
    | SList [Atom (Ident "let"); Atom (Ident name); value] ->
        Let (name, toInstruction value)
    // TODO : set, if, when
    | SList [Atom (Ident "set"); Atom (Ident name); value] ->
        Set (name, toInstruction value)
    | SList [Atom (Ident "if"); cond; thenInstruction; elseInstruction] ->
        If (toInstruction cond, toInstruction thenInstruction, toInstruction elseInstruction)
    | SList [Atom (Ident "if"); cond; thenInstruction] ->
        If (toInstruction cond, toInstruction thenInstruction, Variable "nil")
    | SList (Atom (Ident "when") :: cond :: body) ->
        When (toInstruction cond, List.map toInstruction body)
    | SList (Atom (Ident name) :: args) ->
        Call (name, List.map toInstruction args)
    | _ -> failwith "Expression invalide."

let generateAst (tokens: Token seq) : Instruction list =
    let rec doGenerate acc stream =
        match peek stream with
        | None -> List.rev acc
        | Some _ -> let sexpr, stream = parseSExpr stream
                    doGenerate (toInstruction sexpr :: acc) stream
    doGenerate [] (Streams.stream (List.ofSeq tokens))

// ---- Version avec numéros de ligne (pour les messages d'erreur) ----
// Même grammaire que ci-dessus, mais chaque liste et chaque identifiant est
// enveloppé dans Located. Les fonctions sans lignes restent inchangées.

type LSExpr = LAtom of Token * int
            | LList of LSExpr list * int

let rec parseLSExpr (stream: Stream<Token * int>) : LSExpr * Stream<Token * int> =
    let token, stream = next stream
    match token with
    | Some (OpenParen, ligne) ->
        let elements, stream = parseLElements ligne [] stream
        LList (elements, ligne), stream
    | Some (CloseParen, ligne) -> raise (ErreurPseudoLisp (ligne, "Parenthèse fermante inattendue."))
    | Some (t, ligne) -> LAtom (t, ligne), stream
    | None -> raise (ErreurPseudoLisp (0, "Fin du programme inattendue."))

// ouverture = ligne de la parenthèse ouvrante, pour signaler une parenthèse manquante
and parseLElements ouverture acc stream =
    match peek stream with
    | Some (CloseParen, _) -> List.rev acc, snd (next stream)
    | None -> raise (ErreurPseudoLisp (ouverture, "Parenthèse fermante manquante."))
    | _ ->
        let element, stream = parseLSExpr stream
        parseLElements ouverture (element :: acc) stream

let paramNameL sexpr ligne =
    match sexpr with
    | LAtom (Ident name, _) -> name
    | _ -> raise (ErreurPseudoLisp (ligne, "Nom de paramètre invalide."))

let rec toInstructionL (sexpr: LSExpr) : Instruction =
    match sexpr with
    | LAtom (Ident id, ligne) -> Located (ligne, Variable id)
    | LAtom (token, _) -> toInstruction (Atom token)
    | LList (elements, ligne) ->
        let instruction =
            match elements with
            | LAtom (Ident "defun", _) :: LAtom (Ident name, _) :: LList (parameters, _) :: body ->
                Defun { FunctionName = name
                        Parameters = List.map (fun p -> paramNameL p ligne) parameters
                        Body = List.map toInstructionL body }
            | [LAtom (Ident "let", _); LAtom (Ident name, _); value] ->
                Let (name, toInstructionL value)
            | [LAtom (Ident "set", _); LAtom (Ident name, _); value] ->
                Set (name, toInstructionL value)
            | [LAtom (Ident "if", _); cond; thenInstruction; elseInstruction] ->
                If (toInstructionL cond, toInstructionL thenInstruction, toInstructionL elseInstruction)
            | [LAtom (Ident "if", _); cond; thenInstruction] ->
                If (toInstructionL cond, toInstructionL thenInstruction, Variable "nil")
            | LAtom (Ident "when", _) :: cond :: body ->
                When (toInstructionL cond, List.map toInstructionL body)
            | LAtom (Ident name, _) :: args ->
                Call (name, List.map toInstructionL args)
            | _ -> raise (ErreurPseudoLisp (ligne, "Expression invalide."))
        Located (ligne, instruction)

// Comme generateAst, mais à partir de lexAvecLignes : les erreurs de syntaxe
// et (via Interpreter) d'exécution portent un numéro de ligne.
let generateAstAvecLignes (tokens: (Token * int) list) : Instruction list =
    let rec doGenerate acc stream =
        match peek stream with
        | None -> List.rev acc
        | Some _ -> let sexpr, stream = parseLSExpr stream
                    doGenerate (toInstructionL sexpr :: acc) stream
    doGenerate [] (Streams.stream tokens)
