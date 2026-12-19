let sortedList =
    System.IO.File.ReadLines "input/01.txt"
    |> Seq.map int
    |> Seq.groupBy id
    |> Seq.sortByDescending (snd >> Seq.length)
    |> Seq.map fst

sortedList |> Seq.take 3 |> Seq.reduce (*) |> printfn "Part 1: %A"
sortedList |> Seq.rev |> Seq.take 3 |> Seq.reduce (*) |> printfn "Part 2: %A"
