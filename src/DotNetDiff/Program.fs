namespace DotNetDiff

open System
open System.IO
open System.Text.Json
open System.Text.Json.Serialization

module Program =
  let private usage () =
    String.concat
      Environment.NewLine
      [ "DotNetDiff"
        ""
        "Usage:"
        "  DotNetDiff --before <path> --after <path> [--output <file>] [--public-only] [--max-improvement-passes <n>]"
        ""
        "Arguments:"
        "  --before <path>                Assembly file or directory tree for the older version"
        "  --after <path>                 Assembly file or directory tree for the newer version"
        "  --output <file>                Write JSON report to this path instead of stdout"
        "  --public-only                  Restrict the diff to public and protected API"
        "  --max-improvement-passes <n>   Local repair passes for greedy matching (default: 4)"
        "  --allow-load-errors            Exit successfully even if some assemblies fail to load"
        "  --help                         Show this help text" ]

  let private parseArguments (args: string list) =
    let rec loop beforePath afterPath outputPath publicOnly maxImprovementPasses allowLoadErrors remaining =
      match remaining with
      | [] ->
          match beforePath, afterPath with
          | Some beforeValue, Some afterValue ->
              Ok
                { BeforePath = beforeValue
                  AfterPath = afterValue
                  OutputPath = outputPath
                  PublicOnly = publicOnly
                  MaxImprovementPasses = maxImprovementPasses
                  AllowLoadErrors = allowLoadErrors }
          | _ ->
              Error "Both --before and --after are required."
      | "--before" :: value :: tail -> loop (Some value) afterPath outputPath publicOnly maxImprovementPasses allowLoadErrors tail
      | "--after" :: value :: tail -> loop beforePath (Some value) outputPath publicOnly maxImprovementPasses allowLoadErrors tail
      | "--output" :: value :: tail -> loop beforePath afterPath (Some value) publicOnly maxImprovementPasses allowLoadErrors tail
      | "--public-only" :: tail -> loop beforePath afterPath outputPath true maxImprovementPasses allowLoadErrors tail
      | "--allow-load-errors" :: tail -> loop beforePath afterPath outputPath publicOnly maxImprovementPasses true tail
      | "--max-improvement-passes" :: value :: tail ->
          match Int32.TryParse value with
          | true, parsed when parsed >= 0 -> loop beforePath afterPath outputPath publicOnly parsed allowLoadErrors tail
          | _ -> Error $"Invalid --max-improvement-passes value: {value}"
      | "--help" :: _ -> Error String.Empty
      | unknown :: _ -> Error $"Unknown or incomplete argument: {unknown}"

    loop None None None false 4 false args

  let private serializeReport (report: DiffReport) : string =
    let dto = Dto.toReportDto report
    let serializerOptions =
      JsonSerializerOptions(
        WriteIndented = true,
        DefaultIgnoreCondition = JsonIgnoreCondition.WhenWritingNull
      )

    JsonSerializer.Serialize(dto, serializerOptions)

  let private writeReport (outputPath: string option) (json: string) =
    match outputPath with
    | Some outputPath ->
        let fullOutputPath = Path.GetFullPath outputPath
        let directory = Path.GetDirectoryName fullOutputPath

        if String.IsNullOrWhiteSpace directory |> not then
          Directory.CreateDirectory directory |> ignore

        File.WriteAllText(fullOutputPath, json)
        eprintfn "Wrote diff report to %s" fullOutputPath
    | None ->
        printfn "%s" json

  [<EntryPoint>]
  let main argv =
    match parseArguments (argv |> Array.toList) with
    | Error errorMessage when String.IsNullOrWhiteSpace errorMessage ->
        printfn "%s" (usage ())
        0
    | Error errorMessage ->
        eprintfn "%s" errorMessage
        eprintfn ""
        eprintfn "%s" (usage ())
        1
    | Ok options ->
        try
          let beforeRoot = Path.GetFullPath options.BeforePath
          let afterRoot = Path.GetFullPath options.AfterPath

          let beforeLoad = Reader.loadAssemblies beforeRoot options.PublicOnly
          let afterLoad = Reader.loadAssemblies afterRoot options.PublicOnly

          let assemblies =
            Diff.compareAssembliesWithOptions
              options.MaxImprovementPasses
              beforeLoad.Assemblies
              afterLoad.Assemblies

          let report =
            { BeforeRoot = beforeRoot
              AfterRoot = afterRoot
              CreatedUtc = DateTimeOffset.UtcNow
              PublicOnly = options.PublicOnly
              LoadErrors = beforeLoad.Errors @ afterLoad.Errors
              Assemblies = assemblies }

          let json = serializeReport report
          writeReport options.OutputPath json

          if report.LoadErrors.IsEmpty then
            0
          else
            eprintfn "Comparison completed with %d load error(s):" report.LoadErrors.Length

            for errorMessage in report.LoadErrors do
              eprintfn "  %s" errorMessage

            if options.AllowLoadErrors then
              0
            else
              eprintfn "Comparison incomplete. Re-run with --allow-load-errors to accept partial results."
              2
        with error ->
          eprintfn "%s" error.Message
          1
