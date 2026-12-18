input = strip(read("input/02.txt", String))

function total_distance(input)
    c = Iterators.cycle("roygbv")
    pointer = 1

    for (i, char) in enumerate(c)
        if char == input[pointer]
            pointer += 1
            pointer > length(input) && return (i - 1)
        end
    end
end

function maximal_distance(input)
    input = collect("r" * input)
    max_sequence_distance(c) = findfirst(c, "oygbvr")
    rearranged_input = sort(input, by=max_sequence_distance, rev=true)
    total_distance(rearranged_input)
end

println("Part 1: $(total_distance(input))")
println("Part 2: $(maximal_distance(input))")
