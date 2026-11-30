module PlantUml

open Ast

// ---------------------------------------------------------------
// Génération du diagramme PlantUML.
// Ici on N'EXÉCUTE PAS le programme : on lit seulement l'arbre (les Expr).
// C'est de l'analyse statique.
// ---------------------------------------------------------------

// Ce qu'on retient de chaque fonction déclarée avec defun
type InfoFonction =
    { NomFonction: string
      Parametres: string list
      Locales: string list      // variables créées avec let dans la fonction
      Appels: string list }     // autres fonctions déclarées qu'elle utilise (couplage)

// (nom, paramètres, corps) pour chaque defun du programme
let fonctionsDeclarees (programme: Expr list) : (string * string list * Expr list) list =
    programme
    |> List.choose (fun e ->
        match e with
        | Liste(Symbole "defun" :: Symbole nom :: Liste parametres :: corps) ->
            let noms =
                parametres
                |> List.choose (fun p ->
                    match p with
                    | Symbole s -> Some s
                    | _ -> None)
            Some(nom, noms, corps)
        | _ -> None)

// Tous les noms de variables créées avec (let nom ...) dans une expression, même imbriquée
let rec localesDe (e: Expr) : string list =
    match e with
    | Liste [ Symbole "let"; Symbole nom; valeur ] -> nom :: localesDe valeur
    | Liste elements -> List.collect localesDe elements
    | _ -> []

// Tous les symboles qui apparaissent dans une expression, même imbriquée
let rec symbolesDe (e: Expr) : string list =
    match e with
    | Symbole s -> [ s ]
    | Liste elements -> List.collect symbolesDe elements
    | _ -> []

let analyserFonctions (programme: Expr list) : InfoFonction list =
    let declarees = fonctionsDeclarees programme
    let nomsDeclares = declarees |> List.map (fun (nom, _, _) -> nom)
    declarees
    |> List.map (fun (nom, parametres, corps) ->
        let locales =
            corps
            |> List.collect localesDe
            |> List.distinct
            |> List.filter (fun l -> not (List.contains l parametres))
        // Une fonction "en utilise une autre" si son nom apparaît dans le corps :
        // soit comme appel (double x), soit passée en argument (map add-taxes ...)
        let appels =
            corps
            |> List.collect symbolesDe
            |> List.distinct
            |> List.filter (fun s -> s <> nom && List.contains s nomsDeclares)
        { NomFonction = nom
          Parametres = parametres
          Locales = locales
          Appels = appels })

// PlantUML veut des guillemets autour d'un nom de classe qui contient autre chose
// que des lettres, chiffres et _ (ex : "add-taxes")
let nomPourClasse (nom: string) : string =
    if nom |> Seq.forall (fun c -> System.Char.IsLetterOrDigit c || c = '_') then
        nom
    else
        "\"" + nom + "\""

let genererPlantUml (programme: Expr list) : string =
    let infos = analyserFonctions programme
    let classes =
        infos
        |> List.collect (fun f ->
            let attributs =
                (f.Parametres |> List.map (fun p -> "  " + p + ": param"))
                @ (f.Locales |> List.map (fun l -> "  " + l + ": local"))
            [ "class " + nomPourClasse f.NomFonction + " {" ] @ attributs @ [ "}"; "" ])
    let associations =
        infos
        |> List.collect (fun f ->
            f.Appels |> List.map (fun cible -> nomPourClasse f.NomFonction + " -> " + nomPourClasse cible))
    let lignes = [ "@startuml"; "" ] @ classes @ associations @ [ "@enduml" ]
    String.concat "\n" lignes
