input = strip(read("input/05.txt", String))
raw_ranges, raw_ids = split.(split(input, "\n\n"), "\n")
ids = parse.(Int, raw_ids)
ranges = [parse.(Int, tuple) for tuple in split.(raw_ranges, "-")]

in_range((left, right), id) = left <= id <= right
is_fresh(id) = any(in_range(range, id) for range in ranges)

println("Part 1: $(count(is_fresh, ids))")

sorted_ranges = sort(ranges)
merged_ranges = sorted_ranges[1:1]
for (left, right) in sorted_ranges
    prev_left, prev_right = merged_ranges[end]
    if left <= prev_right
        merged_ranges[end][2] = max(right, prev_right)
    else
        push!(merged_ranges, [left, right])
    end
end

total_id_count = sum([right - left + 1 for (left, right) in merged_ranges])
println("Part 2: $total_id_count")
