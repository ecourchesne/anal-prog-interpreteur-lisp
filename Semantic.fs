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