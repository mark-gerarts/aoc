function parse_line(line)
    parts = split(line)

    parse_lights(raw_lights) = [char == '#' for char in raw_lights[2:(end-1)]]
    parse_button(raw_button) = parse.(Int, split(raw_button[2:(end-1)], ","))
    parse_joltages(raw_joltages) = parse.(Int, split(raw_joltages, ","))

    (
        lights=parse_lights(parts[1]),
        buttons=parse_button.(parts[2:(end-1)]),
        joltages=parse_joltages(parts[end][2:(end-1)])
    )
end

function apply_schematic(lights, schematic)
    [
        (i-1) in schematic ? !light : light
        for (i, light) in enumerate(lights)
    ]
end

function presses_needed_for_indicator_lights(target_state, button_schematics)
    initial_state = fill(false, length(target_state))
    seen_states = Set([initial_state])
    frontier = Set([initial_state])

    for steps_needed in Iterators.countfrom(1)
        new_frontier = Set([])

        for state in frontier, schematic in button_schematics
            new_state = apply_schematic(state, schematic)
            if new_state == target_state
                return steps_needed
            elseif new_state ∉ seen_states
                push!(new_frontier, new_state)
                push!(seen_states, new_state)
            end
        end

        frontier = new_frontier
    end
end

input = parse_line.(readlines("input/10.txt"))
part1 = sum(presses_needed_for_indicator_lights(row.lights, row.buttons) for row in input)
println("Part 1: $part1")

# We solve part 2 with linear programming. E.g. for a line with
# buttons (0) (1) (0,1) and target {2,4}, we create the following LP:
#
# Minimize b0 + b1 s.t.
# - b0 + b2 = 2
# - b1 + b2 = 4
#
# Where bi is the number of times button i is pressed.
import Pkg
Pkg.add(["JuMP", "HiGHS"])

using JuMP
import HiGHS

function presses_needed_for_joltages(target_joltages, buttons)
    model = Model(HiGHS.Optimizer)
    set_silent(model)
    @variable(model, x[eachindex(buttons)] >= 0, Int)
    @objective(model, Min, sum(x))

    for (i, target_joltage) in enumerate(target_joltages)
        button_indices = [index for (index, button) in enumerate(buttons) if i-1 in button]
        @constraint(model, sum(x[idx] for idx in button_indices) == target_joltage)
    end

    optimize!(model)
    trunc(Int, objective_value(model))
end

part2 = sum(presses_needed_for_joltages(row.joltages, row.buttons) for row in input)
println("Part 2: $part2")
