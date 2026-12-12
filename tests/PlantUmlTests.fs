// Cas à intégrer dans la suite xUnit lorsque PlantUml.fs sera disponible.

// Ce fichier prépare les vérifications du générateur PlantUML exigé par
// l'énoncé. Aucune fonction de génération PlantUML n'est présente dans
// l'archive reçue : les tests ne peuvent donc pas encore être exécutés.
// Les attentes suivantes proviennent des trois exemples officiels.

// TODO TEST PLANTUML 01 : Pour l'exemple 1, produire les classes double et
// quadruple, avec x comme paramètre dans chaque classe.

// TODO TEST PLANTUML 02 : Pour l'exemple 1, produire l'association
// quadruple -> double, sans ajouter d'association vers une fonction intégrée.

// TODO TEST PLANTUML 03 : Pour l'exemple 2, ne produire aucune déclaration
// de classe ni association (aucune fonction defun dans ce programme).

// TODO TEST PLANTUML 04 : Pour l'exemple 3, produire les paramètres prices
// et taxable? de calculate et la variable locale prices-with-tax.

// TODO TEST PLANTUML 05 : Pour l'exemple 3, produire la classe add-taxes avec
// le paramètre price, et préserver son nom contenant un trait d'union.

// TODO TEST PLANTUML 06 : Pour l'exemple 3, produire une association de
// calculate vers add-taxes, même lorsque celle-ci est appelée via map.

// TODO TEST PLANTUML 07 : Vérifier qu'une fonction déclarée mais jamais
// appelée est quand même présente dans le résultat de l'analyse statique.

// TODO TEST PLANTUML 08 : Vérifier que plusieurs appels entre deux mêmes
// fonctions ne créent pas de liens UML en double si le format choisi les fusionne.

// TODO TEST PLANTUML 09 : Vérifier que le texte généré est syntaxiquement
// utilisable par PlantUML, et non seulement qu'il contient certains mots.

// TODO TEST PLANTUML 10 : Si le bonus PNG est développé, vérifier qu'un
// fichier image valide est créé à partir du texte PlantUML attendu.
