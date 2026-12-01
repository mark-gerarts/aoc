function parse_input(filename)
    parse_line(line) = split(replace(line, ":" => ""))

    Dict([
        line[1] => Set(line[2:end])
        for line in parse_line.(readlines(filename))
    ])
end

nodes(graph) = union(keys(graph), Iterators.flatten(values(graph)))

function subgraph(graph, start)
    frontier = Set([start])
    new_graph = Dict()

    while !isempty(frontier)
        current = pop!(frontier)
        if !haskey(new_graph, current)
            neighbors = get(graph, current, Set([]))
            new_graph[current] = neighbors
            union!(frontier, neighbors)
        end
    end

    new_graph
end

function indegrees(graph)
    indegrees = Dict(node => 0 for node in nodes(graph))

    for out_nodes in values(graph), node in out_nodes
        indegrees[node] = indegrees[node] + 1
    end

    indegrees
end

function topological_ordening(graph)
    indgr = indegrees(graph)
    nodes = []

    while !isempty(indgr)
        (_, node) = findmin(indgr)
        push!(nodes, node)
        neighbors = get(graph, node, [])
        for neighbor in neighbors
            indgr[neighbor] = indgr[neighbor] - 1
        end

        delete!(indgr, node)
    end

    nodes
end

function pathcount(graph, src, dst)
    src_subgraph = subgraph(graph, src)
    counts = Dict([node => 0 for node in nodes(graph)])
    counts[src] += 1

    for node in topological_ordening(src_subgraph)
        neighbors = src_subgraph[node]
        waycount = get(counts, node, 0)

        for neighbor in neighbors
            counts[neighbor] += waycount
        end
    end

    get(counts, dst, 0)
end

graph = parse_input("input/11.txt")

part1 = pathcount(graph, "you", "out")
println("Part 1: $part1")

svr2fft = pathcount(graph, "svr", "fft")
svr2dac = pathcount(graph, "svr", "dac")
fft2out = pathcount(graph, "fft", "out")
dac2out = pathcount(graph, "dac", "out")
dac2fft = pathcount(graph, "dac", "fft")
fft2dac = pathcount(graph, "fft", "dac")

part2 = svr2fft * fft2dac * dac2out + svr2dac * dac2fft * fft2out
println("Part 2: $part2")
