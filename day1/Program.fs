open System.IO

type Instruction =
    | Left of int
    | Right of int

let parseInstruction line : Instruction =
    let (|Prefix|_|) (p: string) (s: string) =
        if s.StartsWith(p) then
            Some(s.Substring(p.Length).Trim())
        else
            None

    match line with
    | Prefix "L" steps -> Left(int steps)
    | Prefix "R" steps -> Right(int steps)
    | _ -> failwith "Invalid instruction format"

let parseFile (filePath: string) : Instruction list =
    File.ReadAllLines(filePath) |> Array.toList |> List.map parseInstruction

let rotate start instruction =
    match instruction with
    | Left steps -> (start - steps + 100) % 100
    | Right steps -> (start + steps) % 100

let stops initial instructions =
    instructions |> List.scan rotate initial

let numberOfZeroStops stops =
    stops |> List.filter (fun stop -> stop = 0) |> List.length

let numberOfZeroCrossings initial instructions =
    let rotateWithCrossings (start, totalCrossings) instruction =
        match instruction with
        | Left steps ->
            let crossings = steps / 100
            let effectiveSteps = steps % 100

            (start - effectiveSteps + 100) % 100,
            totalCrossings
            + crossings
            + (if start > 0 && (start - effectiveSteps) <= 0 then 1 else 0)
        | Right steps ->
            let crossings = steps / 100
            let effectiveSteps = steps % 100

            (start + effectiveSteps) % 100,
            totalCrossings
            + crossings
            + (if start > 0 && (start + effectiveSteps) >= 100 then
                   1
               else
                   0)

    instructions |> List.scan rotateWithCrossings (initial, 0)

[<EntryPoint>]
let main argv =
    parseFile "sample.txt"
    |> stops 50
    |> numberOfZeroStops
    |> printfn "Sample: Number of stops at 0: %d"

    parseFile "input.txt"
    |> stops 50
    |> numberOfZeroStops
    |> printfn "Input: Number of stops at 0: %d"

    printfn "Part 2:"

    let sampleZeroCrossings = parseFile "sample.txt" |> numberOfZeroCrossings 50
    printfn "Sample crossings detail: %A" sampleZeroCrossings

    sampleZeroCrossings
    |> List.map snd
    |> List.last
    |> printfn "Sample: Number of zero crossings: %d"

    let realZeroCrossings = parseFile "input.txt" |> numberOfZeroCrossings 50
    printfn "Input crossings detail: %A" realZeroCrossings

    realZeroCrossings
    |> List.map snd
    |> List.last
    |> printfn "Input: Number of zero crossings: %d"

    0 // return an integer exit code
