@testitem "Grammar" begin
    struct ExGrammar <: AbstractGrammar
        rules::Vector{Any}
        types::Vector{Symbol}
        bytype::Dict{Symbol, Vector{Int}}
        # ...
        # only partially implementing the AbstractGrammar interface
        # to test the Base.show
    end

    g = ExGrammar([1], [:A], Dict([:A => [1]]))

    @testset "show" begin
        io = IOBuffer()
        Base.show(io, g)
        @test String(take!(io)) == "1: A = 1\n"
    end

    @testset "get_index" begin
        @test g[:A] == [1]
    end

    @testset "Rule and hole domains and types" begin
        grammar = ExGrammar([1, 2, 3], [:A, :B, :B], Dict(:A => [1], :B => [2, 3]))
        rule = RuleNode(2)
        @test HerbCore.get_domain(grammar, rule) == BitVector([false, true, false])
        @test HerbCore.get_type(grammar, rule) == :B
        @test_throws BoundsError HerbCore.get_domain(grammar, RuleNode(4))

        for make_hole in (Hole, UniformHole)
            hole = make_hole(BitVector([false, true, true]))
            @test HerbCore.get_domain(grammar, hole) === hole.domain
            @test HerbCore.get_type(grammar, hole) == :B
            @test_throws ArgumentError HerbCore.get_type(grammar, make_hole(falses(3)))
        end
    end
end
