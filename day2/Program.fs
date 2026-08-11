open libs

type Range = int * int

let parseRanges lines =
    let parseLine line =
        line
        |> String.Split ','
        |> Array.map (fun part ->
            let bounds = part.Split('-') |> Array.map int
            Range(bounds.[0], bounds.[1]))
        |> List.ofArray

    lines |> List.collect parseLine

[<EntryPoint>]
let main argv =

    Say.hello "world"
    0 // return an integer exit code
