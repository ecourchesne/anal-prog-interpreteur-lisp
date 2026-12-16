module PlantUmlTests

open Xunit
open Semantic
open PlantUml
open TestHelpers

let private analyser source = source |> ast |> analyserAst

let private fonction nom parametres locales : FonctionUml =
    { Nom = nom; Parametres = parametres; VariablesLocales = locales }

let private lien source cible : AssociationUml =
    { Source = source; Cible = cible }

let private declaration nom parametres corps =
    Defun { FunctionName = nom; Parameters = parametres; Body = corps }

// Analyse statique : déclarations, ordre, paramètres et variables locales.

[<Theory>]
[<InlineData("")>]
[<InlineData("42 x (let a 1) (set a 2) (+ a 3)")>]
let ``un programme sans defun produit un modele vide`` source =
    let modele = analyser source
    Assert.Equal<ModelePlantUml>({ Fonctions = []; Associations = [] }, modele)

[<Fact>]
let ``une fonction jamais appelee est conservee sans executer son corps`` () =
    let modele = analyser "(defun unused (x) (let y (/ 1 0)) (inconnue x y))"
    Assert.Equal<ModelePlantUml>(
        { Fonctions = [fonction "unused" ["x"] ["y"]]; Associations = [] }, modele)

[<Fact>]
let ``les fonctions gardent leur ordre de declaration`` () =
    let modele = analyser "(defun zebra () 1) (defun alpha () 2) (defun milieu () 3)"
    Assert.Equal<FonctionUml list>(
        [fonction "zebra" [] []; fonction "alpha" [] []; fonction "milieu" [] []], modele.Fonctions)

[<Fact>]
let ``une redeclaration remplace le corps et les parametres en gardant la position initiale`` () =
    let modele = analyser """
        (defun f (ancien) (let obsolete 1) (g))
        (defun g () 0)
        (defun h () 0)
        (defun f (nouveau) (let actuel 2) (h))
    """
    Assert.Equal<ModelePlantUml>(
        { Fonctions = [fonction "f" ["nouveau"] ["actuel"]; fonction "g" [] []; fonction "h" [] []]
          Associations = [lien "f" "h"] }, modele)

[<Fact>]
let ``les noms de fonctions restent sensibles a la casse`` () =
    let modele = analyser "(defun f () (F)) (defun F () 1)"
    Assert.Equal<FonctionUml list>([fonction "f" [] []; fonction "F" [] []], modele.Fonctions)
    Assert.Equal<AssociationUml list>([lien "f" "F"], modele.Associations)

[<Fact>]
let ``les parametres sont dedoublonnes dans leur ordre initial et exclus des locales`` () =
    let modele = analyser "(defun f (z a z) (let a 1) (let y 2) (let x 3) (let y 4) (let z 5))"
    Assert.Equal<FonctionUml list>([fonction "f" ["z"; "a"] ["y"; "x"]], modele.Fonctions)

[<Fact>]
let ``les let sont collectes dans toutes les expressions mais set ne declare pas de variable`` () =
    let modele = analyser """
        (let globale 0)
        (defun f ()
            (let externe (let interne 1))
            (set affectation (let dansSet 2))
            (if (let condition 1) (let alors 2) (let sinon 3))
            (when (let test 1) (let corps1 2) (let corps2 3))
            (list (let argument1 4) (let argument2 5))
            42 variable)
    """
    Assert.Equal<FonctionUml list>(
        [fonction "f" [] ["externe"; "interne"; "dansSet"; "condition"; "alors"; "sinon";
                             "test"; "corps1"; "corps2"; "argument1"; "argument2"]], modele.Fonctions)

[<Fact>]
let ``les defun sont trouves dans toutes les constructions de l AST`` () =
    // Construction directe pour couvrir aussi les déclarations dans les expressions.
    let def nom = declaration nom [] []
    let instructions =
        [ declaration "parent" [] [def "enfant"]
          Let ("x", def "dansLet")
          Set ("x", def "dansSet")
          If (def "conditionIf", def "alors", def "sinon")
          When (def "conditionWhen", [def "corps1"; def "corps2"])
          Call ("list", [def "argument1"; def "argument2"])
          Scalar (ScalarInt 1)
          Variable "x" ]
    let modele = analyserAst instructions
    Assert.Equal<string list>(
        ["parent"; "enfant"; "dansLet"; "dansSet"; "conditionIf"; "alors"; "sinon"
         "conditionWhen"; "corps1"; "corps2"; "argument1"; "argument2"],
        modele.Fonctions |> List.map (fun f -> f.Nom))
    Assert.Empty(modele.Associations)

[<Fact>]
let ``une fonction imbriquee possede ses propres locales et associations`` () =
    let modele = analyser """
        (defun parent (p)
            (let externe 1)
            (defun enfant (q) (let interne 2) (cible)))
        (defun cible () 0)
    """
    Assert.Equal<ModelePlantUml>(
        { Fonctions = [fonction "parent" ["p"] ["externe"]
                       fonction "enfant" ["q"] ["interne"]
                       fonction "cible" [] []]
          Associations = [lien "enfant" "cible"] }, modele)

// Associations : appels directs, références et masquage selon la portée.

[<Fact>]
let ``les appels repetes et references vers une cible ne produisent qu un lien`` () =
    let modele = analyser "(defun source () (cible (cible)) cible (map cible (list 1))) (defun cible () 0)"
    Assert.Equal<AssociationUml list>([lien "source" "cible"], modele.Associations)

[<Fact>]
let ``les associations suivent l ordre des fonctions puis des premiers appels`` () =
    let modele = analyser "(defun z () (b (a)) (b)) (defun a () (b)) (defun b () (a))"
    Assert.Equal<AssociationUml list>(
        [lien "z" "b"; lien "z" "a"; lien "a" "b"; lien "b" "a"], modele.Associations)

[<Fact>]
let ``les appels integres inconnus et globaux ne creent pas d association`` () =
    let modele = analyser """
        (defun f () (+ 1 2) (inconnue) absente)
        (defun cible () 0)
        (f) (cible) (map cible (list 1))
    """
    Assert.Empty(modele.Associations)

[<Fact>]
let ``une fonction utilisateur portant le nom d une primitive reste une cible`` () =
    let modele = analyser "(defun list () 1) (defun f () (list))"
    Assert.Equal<AssociationUml list>([lien "f" "list"], modele.Associations)

[<Fact>]
let ``les recursions directe et mutuelle sont representees`` () =
    let modele = analyser "(defun a () (a) (b)) (defun b () (a))"
    Assert.Equal<AssociationUml list>([lien "a" "a"; lien "a" "b"; lien "b" "a"], modele.Associations)

[<Theory>]
[<InlineData("(let x (cible))")>]
[<InlineData("(set x (cible))")>]
[<InlineData("(if (cible) 1 2)")>]
[<InlineData("(if nil (cible) 2)")>]
[<InlineData("(if t 1 (cible))")>]
[<InlineData("(when (cible) 1)")>]
[<InlineData("(when nil 1 (cible))")>]
[<InlineData("(inconnue (cible))")>]
[<InlineData("(map cible (list 1))")>]
[<InlineData("(reduce cible (list 1 2))")>]
let ``les appels sont collectes dans toutes les expressions meme non executees`` corps =
    let modele = analyser (sprintf "(defun source () %s) (defun cible () 0)" corps)
    Assert.Equal<AssociationUml list>([lien "source" "cible"], modele.Associations)

[<Fact>]
let ``un parametre masque une reference de fonction`` () =
    let modele = analyser "(defun cible () 0) (defun source (cible) (map cible (list 1)) cible)"
    Assert.Empty(modele.Associations)

[<Theory>]
[<InlineData("(let cible 1) cible (map cible (list 1))")>]
[<InlineData("(let x (let cible 1)) cible")>]
[<InlineData("(set x (let cible 1)) cible")>]
[<InlineData("(list (let cible 1) cible) cible")>]
let ``un let masque les references suivantes y compris dans les expressions`` corps =
    let modele = analyser (sprintf "(defun cible () 0) (defun source () %s)" corps)
    Assert.Empty(modele.Associations)

[<Theory>]
[<InlineData("(let cible cible)")>]
[<InlineData("cible (let cible 1)")>]
let ``une reference avant le masquage reste une association`` corps =
    let modele = analyser (sprintf "(defun cible () 0) (defun source () %s)" corps)
    Assert.Equal<AssociationUml list>([lien "source" "cible"], modele.Associations)

[<Fact>]
let ``set ne cree pas de masquage pour une reference ulterieure`` () =
    let modele = analyser "(defun cible () 0) (defun source () (set cible 1) cible)"
    Assert.Equal<AssociationUml list>([lien "source" "cible"], modele.Associations)

[<Theory>]
[<InlineData("(cible)")>]
[<InlineData("(let cible 1) (cible)")>]
let ``les appels directs restent des associations meme si le nom est masque`` corps =
    let modele = analyser (sprintf "(defun cible () 0) (defun source (cible) %s)" corps)
    Assert.Equal<AssociationUml list>([lien "source" "cible"], modele.Associations)

[<Theory>]
[<InlineData("(if (let cible 1) cible cible) cible")>]
[<InlineData("(when (let cible 1) cible) cible")>]
let ``un let dans une condition masque les branches et les instructions suivantes`` corps =
    let modele = analyser (sprintf "(defun cible () 0) (defun source () %s)" corps)
    Assert.Empty(modele.Associations)

[<Theory>]
[<InlineData("(if t (let cible 1) cible)")>]
[<InlineData("(if t cible (let cible 1))")>]
[<InlineData("(if t (let cible 1) 0) cible")>]
[<InlineData("(if t 0 (let cible 1)) cible")>]
[<InlineData("(when t (let cible 1) cible) cible")>]
let ``un let dans une branche ou un corps when ne masque pas les autres portees`` corps =
    let modele = analyser (sprintf "(defun cible () 0) (defun source () %s)" corps)
    Assert.Equal<AssociationUml list>([lien "source" "cible"], modele.Associations)

[<Fact>]
let ``le masquage reste actif dans le corps when et ne fuit pas entre fonctions`` () =
    let modele = analyser """
        (defun cible () 0)
        (defun premiere () (when t (let cible 1) cible))
        (defun seconde () cible)
    """
    Assert.Equal<AssociationUml list>([lien "seconde" "cible"], modele.Associations)

// Formatage : assertions exactes sur le texte et les échappements.

[<Theory>]
[<InlineData("double")>]
[<InlineData("F123")>]
[<InlineData("_fonction")>]
[<InlineData("a_B9")>]
let ``les identifiants ASCII simples restent sans guillemets`` nom =
    Assert.Equal(nom, formaterNomClasse nom)

[<Theory>]
[<InlineData("", "\"\"")>]
[<InlineData("add-taxes", "\"add-taxes\"")>]
[<InlineData("taxable?", "\"taxable?\"")>]
[<InlineData("deux mots", "\"deux mots\"")>]
[<InlineData("123abc", "\"123abc\"")>]
[<InlineData("été", "\"été\"")>]
[<InlineData("a.b", "\"a.b\"")>]
[<InlineData("+", "\"+\"")>]
[<InlineData("avec\"guillemet", "\"avec\\\"guillemet\"")>]
let ``les noms speciaux sont proteges et les guillemets echappes`` nom attendu =
    Assert.Equal(attendu, formaterNomClasse nom)

[<Theory>]
[<InlineData("class")>]
[<InlineData("CLASS")>]
[<InlineData("ClAsS")>]
[<InlineData("interface")>]
[<InlineData("abstract")>]
[<InlineData("end")>]
[<InlineData("note")>]
[<InlineData("namespace")>]
[<InlineData("skinparam")>]
[<InlineData("title")>]
[<InlineData("left")>]
let ``les mots cles PlantUML sont proteges sans distinction de casse`` nom =
    Assert.Equal(sprintf "\"%s\"" nom, formaterNomClasse nom)

[<Fact>]
let ``une classe sans attributs conserve un bloc vide`` () =
    Assert.Equal("class vide {\n}", formaterClasse (fonction "vide" [] []))

[<Fact>]
let ``une classe place les parametres avant les locales avec leurs noms et types`` () =
    Assert.Equal(
        "class \"add-taxes\" {\n  price: param\n  taxable?: param\n  total: local\n  prix-final: local\n}",
        formaterClasse (fonction "add-taxes" ["price"; "taxable?"] ["total"; "prix-final"]))

[<Theory>]
[<InlineData("source", "cible", "source -> cible")>]
[<InlineData("add-taxes", "class", "\"add-taxes\" -> \"class\"")>]
[<InlineData("a\"b", "c\"d", "\"a\\\"b\" -> \"c\\\"d\"")>]
let ``une association formate les deux noms avec une fleche orientee`` source cible attendu =
    Assert.Equal(attendu, formaterAssociation (lien source cible))

[<Fact>]
let ``un modele sans fonctions produit un texte vide`` () =
    Assert.Equal("", genererDepuisModele { Fonctions = []; Associations = [] })

[<Fact>]
let ``un modele sans classes ne produit pas de liens isoles`` () =
    Assert.Equal("", genererDepuisModele { Fonctions = []; Associations = [lien "a" "b"] })

[<Fact>]
let ``une seule classe est encadree sans separateur superflu`` () =
    let modele = { Fonctions = [fonction "f" [] []]; Associations = [] }
    Assert.Equal("@startuml\nclass f {\n}\n@enduml", genererDepuisModele modele)

[<Fact>]
let ``les classes sont separees par une ligne vide sans section de liens vide`` () =
    let modele = { Fonctions = [fonction "z" [] []; fonction "a" [] []]; Associations = [] }
    Assert.Equal("@startuml\nclass z {\n}\n\nclass a {\n}\n@enduml", genererDepuisModele modele)

[<Fact>]
let ``les associations suivent les classes et sont separees par un seul saut de ligne`` () =
    let modele =
        { Fonctions = [fonction "a" ["x"] ["y"]; fonction "b" [] []]
          Associations = [lien "a" "b"; lien "b" "a"] }
    Assert.Equal(
        "@startuml\nclass a {\n  x: param\n  y: local\n}\n\nclass b {\n}\n\na -> b\nb -> a\n@enduml",
        genererDepuisModele modele)

// Intégration avec le lexeur, l'AST et les exemples officiels.

[<Fact>]
let ``exemple 1 genere exactement les classes double quadruple et leur lien unique`` () =
    let instructions = readExample "exemple1.txt" |> ast
    Assert.Equal<ModelePlantUml>(
        { Fonctions = [fonction "double" ["x"] []; fonction "quadruple" ["x"] []]
          Associations = [lien "quadruple" "double"] }, analyserAst instructions)
    Assert.Equal(
        "@startuml\nclass double {\n  x: param\n}\n\nclass quadruple {\n  x: param\n}\n\nquadruple -> double\n@enduml",
        genererPlantUml instructions)

[<Fact>]
let ``exemple 2 ne genere aucun diagramme`` () =
    let instructions = readExample "exemple2.txt" |> ast
    Assert.Equal<ModelePlantUml>({ Fonctions = []; Associations = [] }, analyserAst instructions)
    Assert.Equal("", genererPlantUml instructions)

[<Fact>]
let ``exemple 3 genere les attributs et le lien vers add taxes passe a map`` () =
    let instructions = readExample "exemple3.txt" |> ast
    Assert.Equal<ModelePlantUml>(
        { Fonctions = [fonction "add-taxes" ["price"] []
                       fonction "calculate" ["prices"; "taxable?"] ["prices-with-tax"]]
          Associations = [lien "calculate" "add-taxes"] }, analyserAst instructions)
    Assert.Equal(
        "@startuml\nclass \"add-taxes\" {\n  price: param\n}\n\nclass calculate {\n  prices: param\n  taxable?: param\n  prices-with-tax: local\n}\n\ncalculate -> \"add-taxes\"\n@enduml",
        genererPlantUml instructions)

[<Fact>]
let ``generer un AST vide retourne un texte vide`` () =
    Assert.Equal("", genererPlantUml [])

[<Fact>]
let ``afficher un programme sans fonction necrit aucun caractere`` () =
    let sortie = captureConsole (fun () -> afficherPlantUml (ast "(let x 1) (+ x 2)"))
    Assert.Equal("", sortie)

[<Fact>]
let ``afficher un AST vide necrit aucun caractere`` () =
    let sortie = captureConsole (fun () -> afficherPlantUml [])
    Assert.Equal("", sortie)

[<Fact>]
let ``afficher ecrit le diagramme complet suivi d un saut de ligne`` () =
    let sortie = captureConsole (fun () -> afficherPlantUml (ast "(defun f (x) (let y x))"))
    Assert.Equal("@startuml\nclass f {\n  x: param\n  y: local\n}\n@enduml\n", normalizeNewlines sortie)
