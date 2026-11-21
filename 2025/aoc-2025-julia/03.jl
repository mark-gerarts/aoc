function max_joltage(bank, target_capacity)
    retained_joltages = Int[]
    candidates = bank

    while length(retained_joltages) < target_capacity
        remaining_digits = target_capacity - length(retained_joltages)
        maximal_index = argmax(candidates[begin:(end-remaining_digits+1)])
        push!(retained_joltages, candidates[maximal_index])
        candidates = candidates[(maximal_index+1):end]
    end

    parse(Int, join(retained_joltages))
end

parse_line(line) = parse.(Int, collect(line))
banks = readlines("input/03.txt") .|> parse_line

part1 = sum(max_joltage.(banks, 2))
part2 = sum(max_joltage.(banks, 12))

println("Part 1: $part1")
println("Part 2: $part2")
