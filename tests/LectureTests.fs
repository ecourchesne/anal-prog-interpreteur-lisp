module LectureTests

open Xunit
open Streams

/// Vérifie que la création d'un flux positionne le curseur au début et conserve
/// les caractères dans leur ordre d'origine, sans en consommer aucun.
[<Fact>]
let ``stream initialise son index à zéro`` () =
    let source = "abc"
    let result = stream source
    Assert.Equal(0, result.Index)
    Assert.Equal("abc", System.String.Concat result.Source)

/// Vérifie que peek inspecte le caractère courant sans modifier l'index.
/// Deux lectures successives doivent donc donner exactement le même caractère.
[<Fact>]
let ``peek lit sans avancer`` () =
    let initial = stream "abc"
    Assert.Equal(Some 'a', peek initial)
    Assert.Equal(Some 'a', peek initial)
    Assert.Equal(0, initial.Index)

/// Vérifie que next retourne le caractère courant et un nouveau flux dont
/// le curseur a avancé, tout en laissant le flux d'origine inchangé.
[<Fact>]
let ``next avance sans modifier le flux original`` () =
    let initial = stream "abc"
    let character, advanced = next initial
    Assert.Equal(Some 'a', character)
    Assert.Equal(1, advanced.Index)
    Assert.Equal(0, initial.Index)
    Assert.Equal(Some 'b', peek advanced)

/// Vérifie que les lectures successives respectent l'ordre des caractères
/// et qu'aucun caractère n'est sauté entre deux appels à next.
[<Fact>]
let ``next parcourt le flux dans l ordre`` () =
    let first, s1 = next (stream "ab")
    let second, s2 = next s1
    Assert.Equal(Some 'a', first)
    Assert.Equal(Some 'b', second)
    Assert.Equal(None, peek s2)

/// Vérifie qu'un flux vide ne contient aucun caractère et que peek signale
/// immédiatement sa fin par None, plutôt que de lancer une exception.
[<Fact>]
let ``peek sur un flux vide retourne None`` () =
    Assert.Equal(None, stream "" |> peek)

/// Vérifie qu'après le dernier caractère, next retourne None et un flux
/// avancé. Ce comportement est utilisé pour détecter la fin des entrées.
[<Fact>]
let ``next à la fin retourne None`` () =
    let _, finished = next (stream "x")
    let character, advanced = next finished
    Assert.Equal(None, character)
    Assert.Equal(2, advanced.Index)
