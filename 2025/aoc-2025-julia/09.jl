parse_line(line) = parse.(Int, split(line, ",")) |> Tuple
points = parse_line.(readlines("input/09.txt"))

area((x1, y1), (x2, y2)) = (abs(x2-x1) + 1) * (abs(y2-y1) + 1)

sorted_rectangles = begin
    areas = [
        (p, q, area(p, q))
        for (i, p) in enumerate(points)
        for q in points[(i+1):end]
    ]

    sort!(areas, by=last, rev=true)
end

function intersects(segment, rectangle)
    ((sx1, sy1), (sx2, sy2)) = segment
    ((rx1, ry1), (rx2, ry2)) = rectangle

    rect_left, rect_right = extrema([rx1, rx2])
    rect_bottom, rect_top = extrema([ry1, ry2])
    segment_left, segment_right = extrema([sx1, sx2])
    segment_bottom, segment_top = extrema([sy1, sy2])

    horizontal_line = segment_top == segment_bottom
    if horizontal_line
        rect_bottom < segment_top < rect_top &&
            segment_left < rect_right &&
            segment_right > rect_left
    else
        rect_left < segment_left < rect_right &&
            segment_top > rect_bottom &&
            segment_bottom < rect_top
    end
end

segments = zip(points, vcat(points[2:end], [points[1]]))
valid(rect) = !(any(s -> intersects(s, rect), segments))

part1 = first(rect[3] for rect in sorted_rectangles)
part2 = first(rect[3] for rect in sorted_rectangles if valid(rect))

println("Part 1: $part1")
println("Part 2: $part2")
