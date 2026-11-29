let
    num_splits = 0
    beam_counts = Dict{Int,Int}()

    for line in eachline("input/07.txt")
        for (x, symbol) in enumerate(line)
            if symbol == 'S'
                beam_counts[x] = 1
            elseif symbol == '^' && haskey(beam_counts, x)
                num_splits += 1

                count_above = pop!(beam_counts, x)
                beam_counts[x-1] = count_above + get(beam_counts, x-1, 0)
                beam_counts[x+1] = count_above + get(beam_counts, x+1, 0)
            end
        end
    end

    println("Part 1: $num_splits")
    println("Part 2: $(sum(values(beam_counts)))")
end
