function parse_input(filename)
    parse_line(line) = parse.(Int, split(line, ","))
    parse_line.(readlines(filename))
end

function distance((x1, y1, z1), (x2, y2, z2))
    (x1-x2)^2 + (y1-y2)^2 + (z1-z2)^2
end

function init_distances(coords)
    distances = Vector{Tuple{Int,Int,Int}}()
    n = length(coords)

    for i in 1:(n-1), j in (i+1):n
        push!(distances, (i, j, distance(coords[i], coords[j])))
    end

    sort!(distances, by=last)
end

function connect(circuits, a, b)
    find_circuit(id) = findfirst(c -> id in c, circuits)

    a_index = find_circuit(a)
    b_index = find_circuit(b)

    a_index == b_index && return

    new_circuit = union(circuits[a_index], circuits[b_index])
    circuits[a_index] = new_circuit
    deleteat!(circuits, b_index)
end

coords = parse_input("input/08.txt")
distances = init_distances(coords)

circuits = [Set(i) for i in eachindex(coords)]
for (i, (a, b, distance)) in enumerate(sort(distances, by=x -> x[3]))
    connect(circuits, a, b)

    if i == 1000
        top3_circuits = partialsort(unique(values(circuits)), 1:3, by=x -> length(x), rev=true)
        result = prod(length.(top3_circuits))
        println("Part 1: $result")
    elseif length(circuits) == 1
        result = coords[a][1] * coords[b][1]
        println("Part 2: $result")
        break
    end
end
