ids = parse.(Int, readlines("input/01.txt"))
counts = sort([id => count(==(id), ids) for id in unique(ids)], by=last)

part1 = prod(first.(last(counts, 3)))
part2 = prod(first.(first(counts, 3)))

println("Part 1: $part1")
println("Part 2: $part2")
