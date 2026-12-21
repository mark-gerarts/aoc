let solve pickfn =
    System.IO.File.ReadLines "input/01.txt"
    |> Seq.map int
    |> Seq.groupBy id
    |> Seq.sortByDescending (snd >> Seq.length)
    |> Seq.map fst
    |> pickfn
    |> Seq.reduce (*)

printfn "Part 1: %A" <| solve (Seq.take 3)
printfn "Part 2: %A" <| solve (Seq.rev >> Seq.take 3)
