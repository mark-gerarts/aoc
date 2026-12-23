function matrix_chunk(xs, row_size)
    num_rows = cld(length(xs), row_size)
    matrix = fill('?', num_rows, row_size)

    for (i, c) in enumerate(xs)
        matrix[cld(i, row_size), mod1(i, row_size)] = c
    end

    return matrix
end

function can_print(char_matrix)
    for col in eachcol(char_matrix)
        unique_chars = unique(filter(!=('?'), col))
        if length(unique_chars) > 1
            return false
        end
    end

    true
end

function smallest_repeat(line)
    chars = collect(line)

    for i in eachindex(chars)
        if matrix_chunk(chars, i) |> can_print
            return i
        end
    end

    return length(chars)
end

lines = readlines("input/04.txt")

part1 = sum(smallest_repeat, lines)
part2 = smallest_repeat(join(lines))

println("Part 1: $part1")
println("Part 2: $part2")
