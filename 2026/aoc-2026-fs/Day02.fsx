let distance a b =
    let pattern = "roygbv"
    let indexOf x = Seq.findIndex ((=) x) pattern

    match indexOf a, indexOf b with
    | startIdx, endIdx when endIdx > startIdx -> endIdx - startIdx
    | startIdx, endIdx -> Seq.length pattern - (startIdx - endIdx)

let totalDistance program =
    let rec go currentPos currentDistance program =
        match program with
        | [] -> currentDistance
        | nextPos :: xs -> go nextPos (currentDistance + distance currentPos nextPos) xs

    go 'r' 0 program

let maximalDistance program =
    List.sortByDescending (distance 'r') program |> totalDistance

let program = System.IO.File.ReadAllText "input/02.txt" |> _.Trim() |> Seq.toList

printfn "Part 1: %A" <| totalDistance program
printfn "Part 2: %A" <| maximalDistance program
