module LexerTests

open System
open Xunit
open Lexer
open TestHelpers

/// Vérifie que les nombres entiers sont reconnus en un seul token Integer,
/// même lorsqu'ils comportent plusieurs chiffres ou la valeur zéro.
[<Fact>]
let ``reconnait des entiers`` () =
    Assert.Equal<Token list>([Integer 0; Integer 123], tokens "0 123")

/// Vérifie que les noms de fonctions, les traits d'union et les points
/// d'interrogation autorisés dans les identificateurs sont conservés.
[<Fact>]
let ``reconnait des identificateurs PseudoLisp`` () =
    Assert.Equal<Token list>([Ident "double"; Ident "add-taxes"; Ident "taxable?"],
                             tokens "double add-taxes taxable?")

/// Vérifie que les opérateurs et comparateurs sont traités comme des noms
/// de fonctions, sans séparer les opérateurs constitués de deux caractères.
[<Fact>]
let ``reconnait les operateurs`` () =
    Assert.Equal<Token list>([Ident "+"; Ident "-"; Ident "*"; Ident "/";
                              Ident "<"; Ident ">"; Ident "<="; Ident ">=";
                              Ident "="; Ident "/="],
                             tokens "+ - * / < > <= >= = /=")

/// Vérifie que les parenthèses sont émises dans l'ordre exact nécessaire
/// à la reconstruction des expressions imbriquées par l'analyse syntaxique.
[<Fact>]
let ``conserve les parenthèses et l ordre des tokens`` () =
    Assert.Equal<Token list>([OpenParen; Ident "+"; Integer 2; Integer 3; CloseParen],
                             tokens "(+ 2 3)")

/// Vérifie qu'un texte entre guillemets devient un seul token, y compris
/// lorsqu'il contient des espaces ou des signes qui seraient sinon des tokens.
[<Fact>]
let ``reconnait les textes contenant espaces et symboles`` () =
    Assert.Equal<Token list>([OpenParen; Ident "printfn"; Text "Bonjour (monde)!"; CloseParen],
                             tokens "(printfn \"Bonjour (monde)!\")")

/// Vérifie qu'une chaîne vide est représentée par Text "" et non ignorée.
[<Fact>]
let ``reconnait un texte vide`` () =
    Assert.Equal<Token list>([Text ""], tokens "\"\"")

/// Vérifie que les espaces, tabulations et fins de ligne ne produisent pas
/// de tokens et ne modifient pas le résultat lexical du programme.
[<Fact>]
let ``ignore les differents espaces`` () =
    Assert.Equal<Token list>(tokens "(+ 2 3)", tokens " \t(  +\r\n  2\t3 ) \n")

/// Vérifie que l'absence de contenu produit une séquence de tokens vide,
/// afin que les étapes suivantes puissent gérer un programme vide.
[<Fact>]
let ``accepte une entree vide`` () =
    Assert.Empty(tokens "")

/// Vérifie qu'un caractère absent du lexique ne passe pas silencieusement
/// à l'étape syntaxique comme s'il était valide.
[<Fact>]
let ``rejette un caractere inconnu`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> tokens "(+ 1 @)" |> ignore))
    Assert.Contains("not parsed completely", error.Message)

/// Vérifie qu'une chaîne non terminée est refusée au moment de l'analyse
/// lexicale; son contenu ne doit pas devenir une valeur Text partielle.
[<Fact>]
let ``rejette un texte sans guillemet fermant`` () =
    Assert.ThrowsAny<Exception>(Action(fun () -> tokens "\"bonjour" |> ignore)) |> ignore
