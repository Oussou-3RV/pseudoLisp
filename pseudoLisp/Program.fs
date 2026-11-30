module Program

open System
open System.IO

// Le code de ce fichier s'exécute au lancement du programme.
// Environment.GetCommandLineArgs() donne [chemin du programme; argument1; argument2; ...]
let argv = Environment.GetCommandLineArgs() |> Array.skip 1
let options = argv |> Array.filter (fun a -> a.StartsWith("--"))
let fichiers = argv |> Array.filter (fun a -> not (a.StartsWith("--")))

if fichiers.Length = 0 then
    printfn "Usage : pseudoLisp <fichier.lisp> [--arbre | --uml]"
    exit 1

let afficherArbre = Array.contains "--arbre" options
let genererUml = Array.contains "--uml" options

try
    let texte = File.ReadAllText(fichiers.[0])
    let programme = Parseur.analyser texte
    if genererUml then
        // --uml : on n'exécute pas le programme, on analyse seulement son code
        let uml = PlantUml.genererPlantUml programme
        // Le .puml va dans un dossier "sorties", à côté du dossier qui contient le .lisp
        let dossierSource = Path.GetDirectoryName(Path.GetFullPath(fichiers.[0]))
        let dossierSorties = Path.GetFullPath(Path.Combine(dossierSource, "..", "sorties"))
        Directory.CreateDirectory(dossierSorties) |> ignore
        let nomFichier = Path.GetFileNameWithoutExtension(fichiers.[0]) + ".puml"
        let cheminUml = Path.Combine(dossierSorties, nomFichier)
        File.WriteAllText(cheminUml, uml)
        printfn "%s" uml
        eprintfn "(Fichier écrit : %s)" cheminUml
    elif afficherArbre then
        // --arbre : on n'affiche que l'arbre, on met de côté la sortie normale
        let sortieNormale = Console.Out
        Console.SetOut(TextWriter.Null)
        Evaluateur.executer programme
        Console.SetOut(sortieNormale)
        Evaluateur.arbreDAppel () |> List.iter (printfn "%s")
    else
        Evaluateur.executer programme
with ex ->
    eprintfn "Erreur : %s" ex.Message
    exit 1
