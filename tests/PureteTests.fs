module PureteTests

open Xunit
open Purity
open TestHelpers

let private purete (source: string) : (string * bool) list =
    ast source |> analyserPurete |> List.map (fun r -> (r.NomFonction, r.EstPure))

[<Fact>]
let ``fonction arithmetique est pure`` () =
    Assert.Equal<(string * bool) list>([ ("double", true) ], purete "(defun double (x) (+ x x))")

[<Fact>]
let ``printfn rend impure`` () =
    Assert.Equal<(string * bool) list>([ ("f", false) ], purete "(defun f () (printfn \"a\"))")

[<Fact>]
let ``set d une variable globale rend impure`` () =
    Assert.Equal<(string * bool) list>([ ("f", false) ], purete "(let v 0) (defun f (x) (set v x))")

[<Fact>]
let ``appeler une fonction impure rend impur`` () =
    Assert.Equal<(string * bool) list>(
        [ ("a", false); ("b", false) ],
        purete "(defun a () (printfn 1)) (defun b () (a))")

[<Fact>]
let ``recursion pure reste pure`` () =
    Assert.Equal<(string * bool) list>(
        [ ("fact", true) ],
        purete "(defun fact (n) (if (<= n 2) n (* n (fact (- n 1)))))")
