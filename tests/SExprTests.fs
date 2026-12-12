module SExprTests

open System
open Xunit
open Streams
open Lexer
open Semantic
open TestHelpers

let private parseOne source = parseSExpr (tokens source |> stream)

/// Vérifie qu'un entier isolé est représenté par un atome, sans créer
/// artificiellement une liste autour de ce token.
[<Fact>]
let ``un entier devient un atome`` () =
    let expression, remaining = parseOne "12"
    Assert.Equal<SExpr>(Atom (Integer 12), expression)
    Assert.Equal(None, peek remaining)

/// Vérifie que le parseur reconnaît une expression entre parenthèses et
/// place les éléments dans la même séquence que dans le texte source.
[<Fact>]
let ``analyse une liste simple`` () =
    let expression, remaining = parseOne "(+ 2 3)"
    Assert.Equal<SExpr>(SList [Atom (Ident "+"); Atom (Integer 2); Atom (Integer 3)], expression)
    Assert.Equal(None, peek remaining)

/// Vérifie que les niveaux d'imbrication sont conservés et qu'une opération
/// enfant reste un élément de la liste qui la contient.
[<Fact>]
let ``analyse des listes imbriquees`` () =
    let expression, _ = parseOne "(+ 2 (* 3 4))"
    let expected = SList [Atom (Ident "+"); Atom (Integer 2);
                          SList [Atom (Ident "*"); Atom (Integer 3); Atom (Integer 4)]]
    Assert.Equal<SExpr>(expected, expression)

/// Vérifie qu'une liste vide est une expression syntaxique valide, distincte
/// de la fin du flux. Sa validité sémantique sera vérifiée par generateAst.
[<Fact>]
let ``analyse une liste vide`` () =
    let expression, remaining = parseOne "()"
    Assert.Equal<SExpr>(SList [], expression)
    Assert.Equal(None, peek remaining)

/// Vérifie que parseSExpr consomme exactement une expression et laisse les
/// autres tokens disponibles pour le passage suivant de generateAst.
[<Fact>]
let ``ne consomme pas la seconde expression`` () =
    let expression, remaining = parseOne "(list 1) (+ 2 3)"
    Assert.Equal<SExpr>(SList [Atom (Ident "list"); Atom (Integer 1)], expression)
    Assert.Equal(Some OpenParen, peek remaining)

/// Vérifie qu'une parenthèse fermante sans parenthèse ouvrante est refusée,
/// ce qui empêche la construction d'une arborescence mal formée.
[<Fact>]
let ``rejette une parenthese fermante inattendue`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> parseOne ")" |> ignore))
    Assert.Contains("fermante inattendue", error.Message)

/// Vérifie qu'une parenthèse ouvrante non fermée est détectée lorsque
/// l'analyse syntaxique atteint la fin des tokens.
[<Fact>]
let ``rejette une parenthese fermante manquante`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> parseOne "(+ 1 2" |> ignore))
    Assert.Contains("fermante manquante", error.Message)

/// Vérifie que la lecture directe d'un flux sans token signale une fin
/// inattendue au lieu d'inventer une expression implicite.
[<Fact>]
let ``rejette une lecture d expression en fin de flux`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> parseSExpr (stream ([]: Token list)) |> ignore))
    Assert.Contains("Fin du programme inattendue", error.Message)
