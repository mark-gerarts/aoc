using Test

abstract type Button end

struct Append <: Button; value::Int end
struct Mult <: Button; value::Int end
struct Div <: Button; value::Int end
struct Replace <: Button; old::Int; new::Int end
struct Oct <: Button end
struct Backspace <: Button end

function parse_button(raw_button)
    if raw_button == "[oct]"
        Oct()
    elseif raw_button == "[bksp]"
        Backspace()
    elseif startswith(raw_button, "[*")
        Mult(parse(Int, raw_button[3]))
    elseif startswith(raw_button, "[/")
        Div(parse(Int, raw_button[3]))
    elseif occursin("->", raw_button)
        Replace(parse(Int, raw_button[2]), parse(Int, raw_button[end-1]))
    else
        Append(parse(Int, raw_button[2]))
    end
end

@test parse_button("[1]") == Append(1)
@test parse_button("[*1]") == Mult(1)
@test parse_button("[/1]") == Div(1)
@test parse_button("[1->2]") == Replace(1, 2)
@test parse_button("[oct]") == Oct()
@test parse_button("[bksp]") == Backspace()

digits(value::Int)::Vector{Int} = parse.(Int, collect(string(value)))

press(display::Int, button::Append) = display * 10 + button.value

@test press(12, Append(3)) == 123
@test press(0, Append(1)) == 1

press(display::Int, button::Mult) = display * button.value

@test press(0, Mult(1)) == 0
@test press(2, Mult(6)) == 12

press(display::Int, button::Div) = display ÷ button.value

@test press(118, Div(7)) == 16
@test press(16, Div(7)) == 2

press(display::Int, button::Replace) =
    parse(Int, replace(string(display), string(button.old) => string(button.new)))

@test press(101, Replace(1, 8)) == 808
@test press(0, Replace(0, 8)) == 8

press(display::Int, button::Oct) = parse(Int, string(display, base=8))

@test press(123, Oct()) == 173
@test press(173, Oct()) == 255

press(display::Int, button::Backspace) = display ÷ 10

@test press(12, Backspace()) == 1
@test press(1, Backspace()) == 0

buttons = [parse_button(s) for s in split(Base.read("input/05.txt", String))]

part1 = begin
    # Okay, now for the actual solving... We only need depth 3, so for-loop goes
    # brrr.
    reachable_numbers = Set(0)
    for b1 in buttons
        d1 = press(0, b1)
        push!(reachable_numbers, d1)

        for b2 in buttons
            d2 = press(d1, b2)
            push!(reachable_numbers, d2)

            for b3 in buttons
                d3 = press(d2, b3)
                push!(reachable_numbers, d3)
            end
        end
    end

    sum(reachable_numbers)
end

println("Part 1: $part1")

part2 = begin
    # For part 2 we need a proper search.
    seen = Set(0)
    frontier = [0]
    while !isempty(frontier)
        display = pop!(frontier)

        for button in buttons
            new_value = press(display, button)
            if new_value > 9999
                continue
            end

            if !(new_value in seen)
                push!(frontier, new_value)
            end

            push!(seen, new_value)
        end
    end
    sum(seen)
end

println("Part 2: $part2")
