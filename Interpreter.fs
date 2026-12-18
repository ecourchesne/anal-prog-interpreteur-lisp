module Interpreter

open System
open System.Collections.Generic
open Semantic

// les valeurs qu'on utilise quand le programme roule
type Value = ValueInt of int
           | ValueText of string
           | ValueList of Value list
           | ValueT
           | ValueNil
           | ValueFunction of string   // pour passer une fonction à map ou reduce

// un appel dans l'arbre : le nom, les arguments, le retour et les appels faits dedans
type CallNode = { Name: string
                  Args: (string * Value) list
                  Return: Value
                  Children: CallNode list }

type VirtualMachine = { Functions: Dictionary<string, DefunType>
                        Globals: Dictionary<string, Value>
                        CallStack: Stack<ResizeArray<CallNode>> }

let newVirtualMachine () =
    let callStack = Stack<ResizeArray<CallNode>>()
    callStack.Push (ResizeArray<CallNode>())   // la base, pour les appels qui sont pas dans une fonction
    { Functions = Dictionary<string, DefunType>()
      Globals = Dictionary<string, Value>()
      CallStack = callStack }

let builtins = [ "+"; "-"; "*"; "/"; "<"; ">"; "<="; ">="; "="; "/="
                 "printf"; "printfn"; "list"; "map"; "reduce" ]

let valueToInt value =
    match value with
    | ValueInt i -> i
    | _ -> failwith "Ça doit être un entier."

// pour afficher une valeur
let rec valueToText value =
    match value with
    | ValueInt i -> string i
    | ValueText t -> t
    | ValueList l -> "(" + (l |> List.map valueToText |> String.concat " ") + ")"
    | ValueT -> "t"
    | ValueNil -> "nil"
    | ValueFunction name -> name

// parce que en lisp juste nil est faux
let isTrue value = value <> ValueNil

// compare deux entiers, retourne t ou nil
let compareValues op values =
    match values with
    | [a; b] -> if op (valueToInt a) (valueToInt b) then ValueT else ValueNil
    | _ -> failwith "Une comparaison doit avoir 2 arguments."

// les noms à afficher pour les arguments dans l'arbre (x, p1, fn, liste...)
let callArgs name (values: Value list) (vm: VirtualMachine) =
    match name, values with
    | ("map" | "reduce"), [f; l] -> [ ("fn", f); ("liste", l) ]
    | "list", _ -> [ ("p", ValueList values) ]
    | ("printf" | "printfn"), [v] -> [ ("p", v) ]
    | _ when vm.Functions.ContainsKey name -> List.zip vm.Functions.[name].Parameters values
    | _ -> values |> List.mapi (fun i v -> (sprintf "p%i" (i + 1), v))

// calcule la valeur d'une instruction
// locals = les variables de la fonction (en dehors d'une fonction, c'est juste vm.Globals)
let rec evaluate instruction (locals: Dictionary<string, Value>) (vm: VirtualMachine) : Value =
    match instruction with
    | Scalar (ScalarInt i) -> ValueInt i
    | Scalar (ScalarText t) -> ValueText t
    | Variable name -> evaluateVariable name locals vm
    | Located (ligne, interne) ->
        // les erreurs reçoivent le numéro de ligne de l'instruction la plus profonde
        try evaluate interne locals vm
        with
        | Lexer.ErreurPseudoLisp (_, _) -> reraise ()
        | ex -> raise (Lexer.ErreurPseudoLisp (ligne, ex.Message))
    | Defun defun ->
        // on garde la fonction de côté, elle roule juste quand on l'appelle
        vm.Functions.[defun.FunctionName] <- defun
        ValueNil
    | Let (name, expression) ->
        // on calcule la valeur, on la met dans la variable pis on la retourne
        let v = evaluate expression locals vm
        locals.[name] <- v
        v
    | Set (name, expression) ->
        // comme let, mais la variable doit déjà exister
        let v = evaluate expression locals vm
        if locals.ContainsKey name then locals.[name] <- v
        elif vm.Globals.ContainsKey name then vm.Globals.[name] <- v
        else failwithf "La variable %s n\'existe pas." name
        v
    | If (condition, thenInstruction, elseInstruction) ->
        // on roule juste la bonne branche, sinon la récursion arrête jamais
        if isTrue (evaluate condition locals vm)
        then evaluate thenInstruction locals vm
        else evaluate elseInstruction locals vm
    | When (condition, body) ->
        if isTrue (evaluate condition locals vm)
        then evaluateBody body locals vm
        else ValueNil
    | Call (name, args) ->
        // les arguments en premier, l'appel après
        let values = args |> List.map (fun a -> evaluate a locals vm)
        evaluateCall name values vm

// roule les instructions une par une, retourne la dernière valeur
and evaluateBody body locals vm =
    List.fold (fun _ instruction -> evaluate instruction locals vm) ValueNil body

// cherche dans les locales, après les globales, après les fonctions
and evaluateVariable name (locals: Dictionary<string, Value>) (vm: VirtualMachine) =
    match name with
    | "t" -> ValueT
    | "nil" -> ValueNil
    | _ when locals.ContainsKey name -> locals.[name]
    | _ when vm.Globals.ContainsKey name -> vm.Globals.[name]
    | _ when vm.Functions.ContainsKey name || List.contains name builtins -> ValueFunction name
    | _ -> failwithf "La variable %s n\'existe pas." name

// fait l'appel pis le note dans l'arbre
// la liste vide sur la pile va ramasser les appels faits pendant celui-là
and evaluateCall name values (vm: VirtualMachine) =
    vm.CallStack.Push (ResizeArray<CallNode>())
    let result = executeCall name values vm
    let children = vm.CallStack.Pop ()
    let node = { Name = name
                 Args = callArgs name values vm
                 Return = result
                 Children = List.ofSeq children }
    vm.CallStack.Peek().Add node
    result

// le vrai travail : les fonctions de base, sinon une fonction defun
and executeCall name values (vm: VirtualMachine) =
    match name with
    | "+" -> values |> List.map valueToInt |> List.reduce (+) |> ValueInt
    | "-" -> values |> List.map valueToInt |> List.reduce (-) |> ValueInt
    | "*" -> values |> List.map valueToInt |> List.reduce (*) |> ValueInt
    | "/" -> values |> List.map valueToInt |> List.reduce (/) |> ValueInt
    | "<" -> compareValues (<) values
    | ">" -> compareValues (>) values
    | "<=" -> compareValues (<=) values
    | ">=" -> compareValues (>=) values
    | "=" -> compareValues (=) values
    | "/=" -> compareValues (<>) values
    | "printf" ->
        values |> List.map valueToText |> String.concat " " |> Console.Write
        ValueNil
    | "printfn" ->
        values |> List.map valueToText |> String.concat " " |> Console.WriteLine
        ValueNil
    | "list" -> ValueList values
    | "map" -> evaluateMap values vm
    | "reduce" -> evaluateReduce values vm
    | _ when vm.Functions.ContainsKey name -> callFunction vm.Functions.[name] values vm
    | _ -> failwithf "La fonction %s n\'existe pas." name

// applique la fonction sur chaque élément
// passe par evaluateCall pour que les appels soient dans l'arbre
and evaluateMap values vm =
    match values with
    | [ValueFunction f; ValueList l] -> l |> List.map (fun v -> evaluateCall f [v] vm) |> ValueList
    | _ -> failwith "map doit avoir une fonction pis une liste."

// combine deux par deux : (reduce + (list 2 3 4)) fait (+ (+ 2 3) 4)
and evaluateReduce values vm =
    match values with
    | [ValueFunction f; ValueList l] -> l |> List.reduce (fun acc v -> evaluateCall f [acc; v] vm)
    | _ -> failwith "reduce doit avoir une fonction pis une liste."

// appelle une fonction defun : nouvelles variables locales, après on roule le corps
and callFunction (defun: DefunType) values vm =
    if List.length defun.Parameters <> List.length values then
        failwithf "%s doit avoir %i argument(s)." defun.FunctionName (List.length defun.Parameters)
    let locals = Dictionary<string, Value>()
    List.iter2 (fun param value -> locals.[param] <- value) defun.Parameters values
    evaluateBody defun.Body locals vm

// roule tout le programme, comme dans PseudoForth
let interpret ast vm =
    for instruction in ast do
        evaluate instruction vm.Globals vm |> ignore

// tout l'arbre d'appel
let callTree vm = vm.CallStack.Peek () |> List.ofSeq