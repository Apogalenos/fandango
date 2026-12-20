module Fandango.Written.Tests.BoundaryTests

open System
open System.IO
open System.Reflection
open System.Text.RegularExpressions
open Xunit
open Fandango.Kernel

/// <summary>
/// The folder of the repository, found by walking up from where the tests run to the solution file.
/// </summary>
/// <returns>The folder.</returns>
let private repository () =
    let rec above folder =
        match Directory.GetFiles(folder, "Fandango.slnx") |> Array.length, Path.GetDirectoryName folder |> Option.ofObj with
        | 1, _ -> folder
        | _, Some parent -> above parent
        | _, None -> failwith "the solution file was not found above the tests"

    above AppContext.BaseDirectory

/// <summary>
/// The names a text mentions of a module, as pairs of module and name.
/// </summary>
/// <param name="modules">The module names to look for.</param>
/// <param name="text">The source text.</param>
/// <returns>Each module with the name after the dot, as written.</returns>
let private mentions modules text =
    let names = String.concat "|" modules
    let pattern = $@"(?<![\w.])({names})\.(``[^`]+``|\w+)"

    Regex.Matches(text, pattern)
    |> Seq.map (fun found -> found.Groups[1].Value, found.Groups[2].Value.Trim('`').Trim('|', '_'))
    |> List.ofSeq

/// <summary>
/// The names in the public face of the pattern module, read from its signature file.
/// </summary>
/// <returns>The names of the values, with the active pattern for an onset.</returns>
let private patternFace () =
    let signature = File.ReadAllText(Path.Combine(repository (), "src", "Fandango.Kernel", "Pattern.fsi"))

    Regex.Matches(signature, @"val \(?\|?(\w+)")
    |> Seq.map (fun found -> found.Groups[1].Value)
    |> List.ofSeq

/// <summary>
/// The public static names of a kernel module, read from the compiled assembly, with the bars of an active pattern taken off.
/// </summary>
/// <param name="name">The module's name.</param>
/// <returns>The names of its public static methods and properties.</returns>
let private publicNames name =
    let kernel = typeof<Seed>.Assembly

    [ $"Fandango.Kernel.{name}"; $"Fandango.Kernel.{name}Module" ]
    |> List.choose (fun candidate -> kernel.GetType candidate |> Option.ofObj)
    |> List.filter (fun found -> found.IsAbstract && found.IsSealed)
    |> List.collect (fun found ->
        [ for methodInfo in found.GetMethods(BindingFlags.Public ||| BindingFlags.Static) -> methodInfo.Name.Trim('|')
          for property in found.GetProperties(BindingFlags.Public ||| BindingFlags.Static) -> property.Name ])

let private measured = [ "Time"; "Span"; "Length"; "Count"; "Percent" ]

let private forbidden = [ "Chance"; "Fractions" ]

/// <summary>
/// The uses of kernel names in a source text that are outside the kernel's public face.
/// </summary>
/// <param name="text">The source text.</param>
/// <returns>Each use that is not allowed, as the module and the name.</returns>
let private outsideTheFace text =
    let face = patternFace ()
    let allowed = measured |> List.map (fun name -> name, publicNames name) |> Map.ofList

    mentions ("Pattern" :: measured @ forbidden) text
    |> List.filter (fun (name, member') ->
        match name with
        | "Pattern" -> not (List.contains member' face)
        | _ when List.contains name forbidden -> true
        | _ -> not (List.contains member' (Map.find name allowed)))

/// <summary>
/// The source files of the three components that stand on the kernel.
/// </summary>
/// <returns>The paths of their F# files.</returns>
let private components () =
    [ "Fandango.Written"; "Fandango.Lowering"; "Fandango.Offline" ]
    |> List.collect (fun name ->
        Directory.GetFiles(Path.Combine(repository (), "src", name), "*.fs", SearchOption.AllDirectories)
        |> Array.filter (fun path -> not (path.Contains "/obj/" || path.Contains "/bin/"))
        |> List.ofArray)

[<Fact>]
/// <summary>
/// The written layer, the lowering and the offline writer use no kernel name outside the kernel's public face.
/// </summary>
let ``no component above the kernel uses a kernel name outside its public face`` () =
    let outside = components () |> List.collect (fun path -> File.ReadAllText path |> outsideTheFace |> List.map (fun use' -> Path.GetFileName path, use'))
    Assert.Empty outside

[<Fact>]
/// <summary>
/// The check is not vacuous: the components do use the kernel, through many names.
/// </summary>
let ``the components do use the kernel through its face`` () =
    let used = components () |> List.collect (fun path -> File.ReadAllText path |> mentions ("Pattern" :: measured)) |> List.distinct
    Assert.True(List.length used >= 20, $"only {List.length used} distinct uses were found")
    Assert.Contains(("Pattern", "withinCycle"), used)

[<Fact>]
/// <summary>
/// The check does catch a use outside the face: a hash, a pattern function that does not exist, and a helper that the kernel keeps to itself.
/// </summary>
let ``a use of a hidden kernel name is found`` () =
    let found = outsideTheFace "let a = Chance.unit seed identity purpose\nlet b = Pattern.unroll p\nlet c = Time.plus x y\nlet d = Pattern.query s w p"
    Assert.Equal<(string * string) list>([ "Chance", "unit"; "Pattern", "unroll"; "Time", "plus" ], found)

[<Fact>]
/// <summary>
/// The public face of the pattern module as read from its signature file lists the makers and the query.
/// </summary>
let ``the signature file lists the makers and the query`` () =
    let face = patternFace ()
    Assert.All([ "rest"; "value"; "inOrder"; "together"; "withinCycle"; "excerpt"; "chosen"; "query"; "Onset" ], fun name -> Assert.Contains(name, face))
