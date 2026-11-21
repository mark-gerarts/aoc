grid = readlines("input/04.txt")

paper_positions = Set([
    (x, y)
    for y in eachindex(grid), x in eachindex(grid[1])
    if grid[x][y] == '@'])

neigbors((x, y)) = [
    (x+dx, y+dy)
    for dx in -1:1, dy in -1:1
    if (dx, dy) != (0, 0)
]

is_accessible(paper_positions, pos) =
    count(p -> p in paper_positions, neigbors(pos)) < 4

remove_accessible_papers(paper_positions) =
    filter(p -> !is_accessible(paper_positions, p), paper_positions)

function remove_until_stabilized(paper_positions)
    new_positions = remove_accessible_papers(paper_positions)
    new_positions == paper_positions && return new_positions
    remove_until_stabilized(new_positions)
end

starting_count = length(paper_positions)
after_one_step = remove_accessible_papers(paper_positions) |> length
after_stabilized = remove_until_stabilized(paper_positions) |> length

println("Part 1: $(starting_count - after_one_step)")
println("Part 2: $(starting_count - after_stabilized)")
