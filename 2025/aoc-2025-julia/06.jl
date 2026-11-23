input = readlines("input/06.txt") |> line -> filter(!=(""), line)

parse_operation(op_string) = op_string == "+" ? (+) : (*)
operations = parse_operation.(split(input[end]))

function parse_numbers_part1(raw_numbers)
    parse_line(line) = parse.(Int, split(line))
    numbers = parse_line.(raw_numbers)
    zip(numbers...)
end

function parse_numbers_part2(raw_numbers)
    parsed_numbers = Vector{Vector{Int}}([Int[]])

    for col in eachindex(first(raw_numbers))
        raw_number = strip(join([line[col] for line in raw_numbers]))

        if raw_number == ""
            push!(parsed_numbers, Int[])
        else
            number = parse(Int, raw_number)
            push!(parsed_numbers[end], number)
        end
    end

    parsed_numbers
end

function solve(parse_numbers)
    number_groups = parse_numbers(input[begin:(end-1)])

    sum(
        reduce(operations[i], numbers)
        for (i, numbers) in enumerate(number_groups)
    )
end

println("Part 1: $(solve(parse_numbers_part1))")
println("Part 2: $(solve(parse_numbers_part2))")
