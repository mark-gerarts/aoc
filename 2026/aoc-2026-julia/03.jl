points = sort([
    (x=x, y=y)
    for (y, row) in enumerate(readlines("input/03.txt"))
    for (x, c) in enumerate(row)
    if c == '#'
])
point_set = Set(points)

"""
Takes the top left and bottom left points and check if we can form a square with
this using the available point set.
"""
function forms_square(p₁, p₂)
    p₁.x != p₂.x && return false

    distance = p₂.y - p₁.y
    top_right = (x=p₁.x + distance, y=p₁.y)
    bottom_right = (x=p₁.x + distance, y=p₂.y)

    top_right in point_set && bottom_right in point_set
end

num_squares = sum(
    1 for (i, p₁) in enumerate(points)
    for p₂ in points[(i+1):end]
    if forms_square(p₁, p₂)
)

println("Part 1: $num_squares")
