namespace libs

open System.IO

module Files =
    let parseFile filePath parser =
        File.ReadAllLines(filePath) |> Array.toList |> List.map parser
