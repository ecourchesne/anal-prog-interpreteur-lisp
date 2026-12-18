module InterpreterTests

open System
open Xunit
open Interpreter
open TestHelpers

/// Vérifie les quatre opérations arithmétiques sur des entiers. La division
/// doit tronquer le résultat, conformément au langage PseudoLisp décrit.
[<Theory>]
[<InlineData("(+ 2 3)", 5)>]
[<InlineData("(- 3 10)", -7)>]
[<InlineData("(* 4 6)", 24)>]
[<InlineData("(/ 11 5)", 2)>]
let ``execute les operations arithmetiques`` (source: string) (expected: int) =
    let result, _ = evaluateLast source
    Assert.Equal<Value>(ValueInt expected, result)

/// Vérifie qu'une expression arithmétique imbriquée est calculée de
/// l'intérieur vers l'extérieur et produit le résultat final attendu.
[<Fact>]
let ``evalue correctement les expressions imbriquees`` () =
    let result, _ = evaluateLast "(+ 2 (* 3 4))"
    Assert.Equal<Value>(ValueInt 14, result)

/// Vérifie que les six opérateurs de comparaison produisent t ou nil
/// selon le résultat de la relation entre deux entiers.
[<Theory>]
[<InlineData("(< 2 3)", true)>]
[<InlineData("(< 3 2)", false)>]
[<InlineData("(> 3 2)", true)>]
[<InlineData("(> 2 3)", false)>]
[<InlineData("(<= 3 3)", true)>]
[<InlineData("(<= 4 3)", false)>]
[<InlineData("(>= 3 3)", true)>]
[<InlineData("(>= 2 3)", false)>]
[<InlineData("(= 3 3)", true)>]
[<InlineData("(= 3 4)", false)>]
[<InlineData("(/= 3 4)", true)>]
[<InlineData("(/= 3 3)", false)>]
let ``evalue les comparaisons booleennes`` (source: string) (expected: bool) =
    let result, _ = evaluateLast source
    let expectedValue = if expected then ValueT else ValueNil
    Assert.Equal<Value>(expectedValue, result)

/// Vérifie que la branche vraie d'un if est évaluée lorsque la condition vaut t.
[<Fact>]
let ``if execute la branche vraie`` () =
    let result, _ = evaluateLast "(if t 12 99)"
    Assert.Equal<Value>(ValueInt 12, result)

/// Vérifie que la branche fausse d'un if est évaluée lorsque la condition
/// vaut nil, sans prendre le chemin de la condition vraie.
[<Fact>]
let ``if execute la branche fausse`` () =
    let result, _ = evaluateLast "(if nil 12 99)"
    Assert.Equal<Value>(ValueInt 99, result)

/// Vérifie la convention Lisp selon laquelle seule la valeur nil est fausse.
/// La valeur entière zéro doit donc emprunter la branche vraie du if.
[<Fact>]
let ``zero est considere vrai`` () =
    let result, _ = evaluateLast "(if 0 1 2)"
    Assert.Equal<Value>(ValueInt 1, result)

/// Vérifie qu'un if n'évalue jamais sa branche inutilisée. Une référence
/// inconnue dans cette branche ne doit donc déclencher aucune erreur.
[<Fact>]
let ``if n evalue pas la branche ignoree`` () =
    let result, _ = evaluateLast "(if t 1 variable-inconnue)"
    Assert.Equal<Value>(ValueInt 1, result)

/// Vérifie qu'un if sans else retourne nil lorsque sa condition est fausse.
[<Fact>]
let ``if sans else retourne nil si faux`` () =
    let result, _ = evaluateLast "(if nil 10)"
    Assert.Equal<Value>(ValueNil, result)

/// Vérifie qu'un when vrai exécute chacune des instructions de son corps
/// et retourne la valeur calculée par la dernière instruction.
[<Fact>]
let ``when vrai execute tout son corps`` () =
    let result, vm = evaluateLast "(let x 0) (when t (set x 1) (set x 2))"
    Assert.Equal<Value>(ValueInt 2, result)
    Assert.Equal<Value>(ValueInt 2, vm.Globals.["x"])

/// Vérifie qu'un when faux n'exécute aucune instruction et retourne nil.
/// Une modification potentielle de variable ne doit pas se produire.
[<Fact>]
let ``when faux laisse les variables intactes`` () =
    let result, vm = evaluateLast "(let x 0) (when nil (set x 1))"
    Assert.Equal<Value>(ValueNil, result)
    Assert.Equal<Value>(ValueInt 0, vm.Globals.["x"])

/// Vérifie que let crée une variable et permet de la réutiliser dans une
/// expression suivante du même programme.
[<Fact>]
let ``let declare une variable reutilisable`` () =
    let result, vm = evaluateLast "(let x 12) (+ x 2)"
    Assert.Equal<Value>(ValueInt 14, result)
    Assert.Equal<Value>(ValueInt 12, vm.Globals.["x"])

/// Vérifie que set modifie la valeur d'une variable existante et que les
/// instructions suivantes observent bien la nouvelle valeur.
[<Fact>]
let ``set modifie une variable existante`` () =
    let result, vm = evaluateLast "(let x 12) (set x 20) (+ x 2)"
    Assert.Equal<Value>(ValueInt 22, result)
    Assert.Equal<Value>(ValueInt 20, vm.Globals.["x"])

/// Vérifie que set refuse de créer implicitement une variable inconnue.
/// Ce cas doit rester distinct d'une déclaration par let.
[<Fact>]
let ``set refuse une variable inexistante`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> run "(set inconnu 3)" |> ignore))
    Assert.Contains("variable inconnu n\'existe pas", error.Message)

/// Vérifie que les paramètres et variables let créés dans une fonction
/// ne deviennent pas accidentellement des variables globales.
[<Fact>]
let ``les variables locales restent dans leur fonction`` () =
    let result, vm = evaluateLast "(defun f (x) (let temp (+ x 1)) temp) (f 5)"
    Assert.Equal<Value>(ValueInt 6, result)
    Assert.False(vm.Globals.ContainsKey "x")
    Assert.False(vm.Globals.ContainsKey "temp")

/// Vérifie qu'un paramètre local portant le même nom qu'une globale masque
/// cette dernière, sans modifier sa valeur à la fin de l'appel.
[<Fact>]
let ``les parametres masquent les variables globales`` () =
    let result, vm = evaluateLast "(let x 99) (defun f (x) (+ x 1)) (f 4)"
    Assert.Equal<Value>(ValueInt 5, result)
    Assert.Equal<Value>(ValueInt 99, vm.Globals.["x"])

/// Vérifie que set opère sur la variable locale prioritaire et n'affecte
/// pas une variable globale portant le même identificateur.
[<Fact>]
let ``set privilegie la variable locale`` () =
    let result, vm = evaluateLast "(let x 90) (defun f (x) (set x 2) x) (f 5)"
    Assert.Equal<Value>(ValueInt 2, result)
    Assert.Equal<Value>(ValueInt 90, vm.Globals.["x"])

/// Vérifie qu'une fonction peut consulter et modifier une variable globale
/// lorsqu'aucune variable locale ne porte ce nom.
[<Fact>]
let ``une fonction peut modifier une globale`` () =
    let result, vm = evaluateLast "(let total 2) (defun f () (set total 7)) (f) total"
    Assert.Equal<Value>(ValueInt 7, result)
    Assert.Equal<Value>(ValueInt 7, vm.Globals.["total"])

/// Vérifie qu'une déclaration defun enregistre la fonction sans exécuter
/// son corps; celui-ci n'est évalué que lors d'un appel explicite.
[<Fact>]
let ``defun ne lance pas son corps a la declaration`` () =
    let vm = run "(defun f () (printfn \"inattendu\"))"
    Assert.True(vm.Functions.ContainsKey "f")
    Assert.Empty(callTree vm)

/// Vérifie la transmission des arguments positionnels et le retour de la
/// dernière instruction du corps d'une fonction définie par l'utilisateur.
[<Fact>]
let ``une fonction utilise ses parametres et retourne son resultat`` () =
    let result, _ = evaluateLast "(defun addition (a b) (+ a b)) (addition 4 7)"
    Assert.Equal<Value>(ValueInt 11, result)

/// Vérifie que le corps d'une fonction peut contenir plusieurs instructions
/// et que le résultat retourné est celui de la dernière expression.
[<Fact>]
let ``une fonction retourne sa derniere expression`` () =
    let result, _ = evaluateLast "(defun f (x) (let y (+ x 1)) (* y 2)) (f 4)"
    Assert.Equal<Value>(ValueInt 10, result)

/// Vérifie que les fonctions peuvent s'appeler les unes les autres et que
/// les appels imbriqués transmettent correctement les résultats intermédiaires.
[<Fact>]
let ``les fonctions imbriquees calculent la valeur attendue`` () =
    let result, _ = evaluateLast "(defun double (x) (+ x x)) (defun quadruple (x) (double (double x))) (quadruple 6)"
    Assert.Equal<Value>(ValueInt 24, result)

/// Vérifie le bonus de récursion en calculant une factorielle, y compris
/// l'arrêt au cas de base qui empêche les appels récursifs infinis.
[<Fact>]
let ``une fonction recursive atteint son cas de base`` () =
    let source = "(defun fact (n) (if (<= n 1) 1 (* n (fact (- n 1))))) (fact 5)"
    let result, _ = evaluateLast source
    Assert.Equal<Value>(ValueInt 120, result)

/// Vérifie qu'une fonction signale un nombre incorrect d'arguments au lieu
/// de laisser des paramètres sans valeur ou de perdre des arguments.
[<Fact>]
let ``une fonction refuse une mauvaise arite`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> run "(defun f (x y) (+ x y)) (f 1)" |> ignore))
    Assert.Contains("2 argument(s)", error.Message)

/// Vérifie que l'appel d'un nom qui n'existe ni parmi les fonctions
/// utilisateur ni parmi les fonctions intégrées est rejeté.
[<Fact>]
let ``un appel a une fonction inconnue echoue`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> run "(fonction-inconnue 1)" |> ignore))
    Assert.Contains("fonction-inconnue", error.Message)

/// Vérifie que l'utilisation d'une variable non déclarée est signalée,
/// plutôt que d'être interprétée comme une valeur implicite.
[<Fact>]
let ``une variable inconnue est rejetee`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> run "(printfn inconnue)" |> ignore))
    Assert.Contains("inconnue", error.Message)

/// Vérifie que list construit une valeur composée en préservant l'ordre
/// et les valeurs de tous ses éléments.
[<Fact>]
let ``list cree une liste de valeurs`` () =
    let result, _ = evaluateLast "(list 1 2 3)"
    Assert.Equal<Value>(ValueList [ValueInt 1; ValueInt 2; ValueInt 3], result)

/// Vérifie que list accepte zéro élément et renvoie une liste vide,
/// distincte de nil et d'un entier.
[<Fact>]
let ``list peut etre vide`` () =
    let result, _ = evaluateLast "(list)"
    Assert.Equal<Value>(ValueList [], result)

/// Vérifie que map appelle la fonction fournie sur chaque élément,
/// conserve leur ordre et retourne une nouvelle liste transformée.
[<Fact>]
let ``map applique une fonction utilisateur`` () =
    let result, _ = evaluateLast "(defun double (x) (+ x x)) (map double (list 1 2 3))"
    Assert.Equal<Value>(ValueList [ValueInt 2; ValueInt 4; ValueInt 6], result)

/// Vérifie que map ne lance aucun appel de la fonction appliquée lorsqu'il
/// reçoit une liste vide; le résultat doit aussi être une liste vide.
[<Fact>]
let ``map sur liste vide retourne liste vide`` () =
    let result, vm = evaluateLast "(defun double (x) (+ x x)) (map double (list))"
    Assert.Equal<Value>(ValueList [], result)
    let mapNode = callTree vm |> List.last
    Assert.Empty(mapNode.Children)

/// Vérifie que reduce combine les éléments par additions successives,
/// chaque accumulation devenant l'argument de l'opération suivante.
[<Fact>]
let ``reduce additionne une liste`` () =
    let result, _ = evaluateLast "(reduce + (list 2 4 6))"
    Assert.Equal<Value>(ValueInt 12, result)

/// Vérifie que reduce accepte également la multiplication en tant que
/// fonction d'agrégation et respecte le résultat final attendu.
[<Fact>]
let ``reduce multiplie une liste`` () =
    let result, _ = evaluateLast "(reduce * (list 2 4 6))"
    Assert.Equal<Value>(ValueInt 48, result)

/// Vérifie qu'une liste à un seul élément est retournée directement par
/// reduce, sans qu'un appel de réduction binaire supplémentaire soit créé.
[<Fact>]
let ``reduce conserve l unique element`` () =
    let result, vm = evaluateLast "(reduce + (list 8))"
    Assert.Equal<Value>(ValueInt 8, result)
    let reduction = callTree vm |> List.last
    Assert.Empty(reduction.Children)

/// Documente la limite actuelle : reduce ne sait pas réduire une liste
/// vide et doit signaler l'absence de valeur initiale.
[<Fact>]
let ``reduce sur liste vide signale une erreur`` () =
    Assert.ThrowsAny<Exception>(Action(fun () -> run "(reduce + (list))" |> ignore)) |> ignore

/// Vérifie que map et reduce exigent un nom de fonction et une liste.
/// Des arguments d'un autre type doivent être rejetés explicitement.
[<Theory>]
[<InlineData("(map 2 (list 1 2))")>]
[<InlineData("(reduce + 2)")>]
let ``map et reduce rejettent des arguments incorrects`` (source: string) =
    Assert.ThrowsAny<Exception>(Action(fun () -> run source |> ignore)) |> ignore

/// Vérifie que la division par zéro provoque une erreur au lieu de produire
/// une valeur numérique incorrecte ou de poursuivre l'exécution.
[<Fact>]
let ``division par zero provoque une erreur`` () =
    Assert.Throws<DivideByZeroException>(Action(fun () -> run "(/ 4 0)" |> ignore)) |> ignore

/// Vérifie qu'une opération numérique refuse une valeur textuelle lorsqu'un
/// entier est requis, et ne la convertit pas silencieusement.
[<Fact>]
let ``arithmetique refuse un texte`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> run "(+ 1 \"deux\")" |> ignore))
    Assert.Contains("entier", error.Message)

/// Vérifie qu'une comparaison exige exactement deux opérandes pour que
/// l'exécution ne produise pas de résultat booléen ambigu.
[<Fact>]
let ``comparaison refuse une mauvaise arite`` () =
    let error = Assert.ThrowsAny<Exception>(Action(fun () -> run "(> 1)" |> ignore))
    Assert.Contains("2 arguments", error.Message)

/// Vérifie que chaque exécution commence avec un environnement indépendant.
/// Les définitions et valeurs d'une autre machine ne doivent pas être reprises.
[<Fact>]
let ``deux machines ne partagent pas leurs variables`` () =
    let first = run "(let x 42)"
    let second = newVirtualMachine ()
    Assert.Equal<Value>(ValueInt 42, first.Globals.["x"])
    Assert.False(second.Globals.ContainsKey "x")
    Assert.Empty(callTree second)
