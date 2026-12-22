points = sort([
    (x=x, y=y)
    for (y, row) in enumerate(eachline("input/03.txt"))
    for (x, c) in enumerate(row)
    if c == '#'
])
point_set = Set(points)

@enum SquareKind AxisAligned RotatedSquare NoSquare

function forms_square(p₁, p₂)::SquareKind
    dx = p₂.x - p₁.x
    dy = p₂.y - p₁.y

    bottom_left = (x=p₁.x - dy, y=p₁.y + dx)
    bottom_right = (x=p₂.x - dy, y=p₂.y + dx)

    seen_before(p) = p.x < p₁.x || (p.x == p₁.x && p.y <= p₁.y)
    if seen_before(bottom_left) || seen_before(bottom_right)
        return NoSquare
    end

    square = bottom_left in point_set && bottom_right in point_set
    if !square
        return NoSquare
    end

    (dx == 0 || dy == 0) ? AxisAligned : RotatedSquare
end

squares = [
    forms_square(p₁, p₂)
    for (i, p₁) in enumerate(points)
    for p₂ in points[(i+1):end]
    if forms_square(p₁, p₂) != NoSquare
]

part1 = count(==(AxisAligned), squares)
part2 = length(squares)

println("Part 1: $part1")
println("Part 2: $part2")
