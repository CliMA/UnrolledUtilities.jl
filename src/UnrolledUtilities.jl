"""
    UnrolledUtilities

Compile-time loop unrolling for statically sized iterators, such as `Tuple`s,
`NamedTuple`s, `SVector`s, [`StaticOneTo`](@ref)s, and
[`StaticBitVector`](@ref)s. The exported functions are unrolled analogues of
functions from `Base` and `Base.Iterators` that stay type-stable and free of
allocations for long and heterogeneous iterators, which lets them run in GPU
kernels and constant-fold results that are used as type parameters.

- Modification and slicing: [`unrolled_push`](@ref), [`unrolled_append`](@ref),
  [`unrolled_prepend`](@ref), [`unrolled_take`](@ref), [`unrolled_drop`](@ref),
  [`unrolled_setindex`](@ref), and [`unrolled_insert`](@ref).
- Mapping, iteration, and reductions: [`unrolled_map`](@ref),
  [`unrolled_foreach`](@ref), [`unrolled_any`](@ref), [`unrolled_all`](@ref),
  [`unrolled_reduce`](@ref), [`unrolled_mapreduce`](@ref),
  [`unrolled_accumulate`](@ref), [`unrolled_sum`](@ref),
  [`unrolled_prod`](@ref), [`unrolled_cumsum`](@ref),
  [`unrolled_cumprod`](@ref), and [`unrolled_count`](@ref).
- Extrema, searching, and indexing: [`unrolled_maximum`](@ref),
  [`unrolled_minimum`](@ref), [`unrolled_extrema`](@ref),
  [`unrolled_findmax`](@ref), [`unrolled_findmin`](@ref),
  [`unrolled_argmax`](@ref), [`unrolled_argmin`](@ref),
  [`unrolled_findfirst`](@ref), [`unrolled_findlast`](@ref),
  [`unrolled_argfirst`](@ref), [`unrolled_arglast`](@ref), and
  [`unrolled_applyat`](@ref).
- Membership, uniqueness, and filtering: [`unrolled_in`](@ref),
  [`unrolled_unique`](@ref), [`unrolled_allunique`](@ref),
  [`unrolled_allequal`](@ref), [`unrolled_filter`](@ref), and
  [`unrolled_split`](@ref).
- Combinators and partitioning: [`unrolled_flatten`](@ref),
  [`unrolled_flatmap`](@ref), [`unrolled_product`](@ref),
  [`unrolled_cycle`](@ref), and [`unrolled_partition`](@ref).
"""
module UnrolledUtilities

export StaticSequence,
    StaticOneTo,
    StaticBitVector,
    unrolled_push,
    unrolled_append,
    unrolled_prepend,
    unrolled_take,
    unrolled_drop,
    unrolled_setindex,
    unrolled_insert,
    unrolled_map,
    unrolled_any,
    unrolled_all,
    unrolled_foreach,
    unrolled_reduce,
    unrolled_mapreduce,
    unrolled_accumulate,
    unrolled_applyat,
    unrolled_in,
    unrolled_unique,
    unrolled_allunique,
    unrolled_allequal,
    unrolled_sum,
    unrolled_prod,
    unrolled_cumsum,
    unrolled_cumprod,
    unrolled_count,
    unrolled_maximum,
    unrolled_minimum,
    unrolled_extrema,
    unrolled_findmax,
    unrolled_findmin,
    unrolled_argmax,
    unrolled_argmin,
    unrolled_findfirst,
    unrolled_findlast,
    unrolled_argfirst,
    unrolled_arglast,
    unrolled_filter,
    unrolled_split,
    unrolled_flatten,
    unrolled_flatmap,
    unrolled_product,
    unrolled_cycle,
    unrolled_partition

##
## Internal types and functions
##

include("unrollable_iterator_interface.jl")

# Analogue of the non-public Base._InitialValue for reduction and accumulation.
struct NoInit end

@inline empty_reduction_value(::NoInit) = throw(
    ArgumentError("reducing over an empty iterator requires an init value"),
)
@inline empty_reduction_value(init) = init

# Analogue of the non-public Base.reduce_first for the first item of a reduction
# without init. Sums widen a first Bool or small integer to an Int or UInt, and
# products widen a first small integer, as in Base.sum and Base.prod.
@inline reduction_first(op::O, item) where {O} = item
@inline reduction_first(
    op::Union{typeof(Base.add_sum), typeof(Base.mul_prod)},
    item,
) = Base.reduce_first(op, item)

Base.@propagate_inbounds first_mapreduce_value(
    f::F,
    op::O,
    itr,
    ::NoInit,
) where {F, O} = reduction_first(op, f(generic_getindex(itr, 1)))
Base.@propagate_inbounds first_mapreduce_value(
    f::F,
    op::O,
    itr,
    init,
) where {F, O} = op(init, f(generic_getindex(itr, 1)))
Base.@propagate_inbounds first_mapreduce_value(
    f::F,
    op::O,
    itr::Tuple,
    ::NoInit,
) where {F, O} = reduction_first(op, f(getfield(itr, 1)))
Base.@propagate_inbounds first_mapreduce_value(
    f::F,
    op::O,
    itr::Tuple,
    init,
) where {F, O} = op(init, f(getfield(itr, 1)))

# Analogue of Base.splat whose call method is defined in this module. The call
# method of Base.Splat cannot carry this module's recursion relation, so
# recursion through it is limited by the compiler's heuristic, which widens
# nested reductions such as ClimaCore's tensor projections to Any.
@inline splat_call(f::F) where {F} =
    items -> (Base.@_propagate_inbounds_meta; f(items...))

# Analogue of ∘, but with only one function argument and guaranteed inlining.
# Base's ∘ leads to type instabilities in unit tests on Julia 1.10 and 1.11.
@inline ⋅(f1::F1, f2::F2) where {F1, F2} =
    x -> (Base.@_propagate_inbounds_meta; f1(f2(x)))
@inline ⋅(::Type{T}, f::F) where {T, F} =
    x -> (Base.@_propagate_inbounds_meta; T(f(x)))
@inline ⋅(::Type{T1}, ::Type{T2}) where {T1, T2} =
    x -> (Base.@_propagate_inbounds_meta; T1(T2(x)))

##
## Types with optimized methods for unrolled functions
##

"""
    StaticSequence{N}

Abstract supertype for indexable iterators with a compile-time constant length
`N`.

Subtypes:
- [`StaticOneTo`](@ref): the integers from `1` to `N`, without storage.
- [`StaticBitVector`](@ref): `N` `Bool`s packed into unsigned integers.

Subtypes implement [`generic_getindex`](@ref)`(itr, n)` for `1 ≤ n ≤ N` and
inherit `length`, `firstindex`, `lastindex`, `getindex`, and `iterate`.
"""
abstract type StaticSequence{N} end

@inline Base.length(::StaticSequence{N}) where {N} = N
@inline Base.firstindex(::StaticSequence) = 1
@inline Base.lastindex(itr::StaticSequence) = length(itr)
Base.@propagate_inbounds function Base.getindex(itr::StaticSequence, n::Integer)
    @boundscheck (n < 1 || n > length(itr)) && Base.throw_boundserror(itr, n)
    return generic_getindex(itr, n)
end
@inline Base.iterate(itr::StaticSequence, n = 1) =
    n > length(itr) ? nothing : (generic_getindex(itr, n), n + 1)
@inline Base.iterate(
    itr::Iterators.Reverse{<:StaticSequence},
    n = length(itr),
) = n < 1 ? nothing : (generic_getindex(itr.itr, n), n - 1)

include("StaticOneTo.jl")
include("StaticBitVector.jl")

@inline static_range(itr) = StaticOneTo(length(itr))

##
## Functions unrolled using either hard-coded or generated expressions
##

include("manually_unrolled_functions.jl")

# The unrolled_map function could also be implemented in terms of ntuple, but
# then it would be subject to the same recursion limit as ntuple. On Julia 1.10,
# this leads to type instabilities in several unit tests for nested iterators.
Base.@propagate_inbounds unrolled_map_into_tuple(f::F, itr) where {F} =
    _unrolled_map(Val(length(itr)), f, itr)
Base.@propagate_inbounds unrolled_map_into(output_type, f::F, itr) where {F} =
    constructor_from_tuple(output_type)(unrolled_map_into_tuple(f, itr))

# Base's Tuple() and values(n) splats and hits the max_tuple_splat limit of 32 
Base.@propagate_inbounds named_tuple_values(nt::NamedTuple) =
    unrolled_map_into_tuple(identity, nt)

# Avoid the max_tuple_splat limit of 32 items from base/compiler/types.jl.
Base.@propagate_inbounds unrolled_push_into(output_type, itr, item) =
    constructor_from_tuple(output_type)(
        itr isa Tuple && length(itr) <= 32 ? (itr..., item) :
        unrolled_map_into_tuple(StaticOneTo(length(itr) + 1)) do n
            Base.@_propagate_inbounds_meta
            n <= length(itr) ? generic_getindex(itr, n) : item
        end,
    )

"""
    unrolled_push(itr, items...)

Return a container with `items` appended to `itr`, as a non-mutating analogue
of `push!`.

# Examples
```julia
unrolled_push((1, 2), 3, 4) # (1, 2, 3, 4)
unrolled_push((1, 2), (3,)) # (1, 2, (3,))
```

See also [`unrolled_append`](@ref), [`unrolled_insert`](@ref).
"""
Base.@propagate_inbounds unrolled_push(itr, item) =
    unrolled_push_into(inferred_output_type(itr, item), itr, item)
Base.@propagate_inbounds unrolled_push(itr, items...) =
    unrolled_reduce(unrolled_push, items, itr)

Base.@propagate_inbounds unrolled_append_into(output_type, itr1, itr2) =
    constructor_from_tuple(output_type)(
        itr1 isa Tuple && itr2 isa Tuple && length(itr1) + length(itr2) <= 32 ?
        (itr1..., itr2...) :
        unrolled_map_into_tuple(StaticOneTo(length(itr1) + length(itr2))) do n
            Base.@_propagate_inbounds_meta
            n <= length(itr1) ? generic_getindex(itr1, n) :
            generic_getindex(itr2, n - length(itr1))
        end,
    )

"""
    unrolled_append(itr, itrs...)

Return a container with the items of `itr` followed by the items of `itrs`, as
a non-mutating analogue of `append!`.

# Examples
```julia
unrolled_append((1, 2), (3, 4), (5,)) # (1, 2, 3, 4, 5)
```

See also [`unrolled_prepend`](@ref), [`unrolled_flatten`](@ref).
"""
Base.@propagate_inbounds unrolled_append(itr1::Tuple, itr2::Tuple) =
    length(itr1) <= 32 && length(itr2) <= 32 ? (itr1..., itr2...) :
    unrolled_append_into(Tuple, itr1, itr2)
Base.@propagate_inbounds unrolled_append(itr1, itr2) =
    unrolled_append_into(promoted_output_type(itr1, itr2), itr1, itr2)
Base.@propagate_inbounds unrolled_append(itr, itrs...) =
    _unrolled_flatten(Val(1 + length(itrs)), Val(1), (itr, itrs...))

"""
    unrolled_prepend(itr, itrs...)

Return `unrolled_append(itrs..., itr)`, as a non-mutating analogue of
`prepend!`.

# Examples
```julia
unrolled_prepend((3, 4), (1, 2)) # (1, 2, 3, 4)
```

See also [`unrolled_append`](@ref).
"""
Base.@propagate_inbounds unrolled_prepend(itr, itrs...) =
    unrolled_append(itrs..., itr)

# Here and in the other functions with compile-time indices, the check of the
# index is a @boundscheck block and the indexing is @inbounds, so that the check
# is elided under @inbounds and the indexing compiles without its own checks.
Base.@propagate_inbounds function unrolled_take_into(
    output_type,
    itr,
    ::Val{N},
) where {N}
    @boundscheck (N < 0 || N > length(itr)) && Base.throw_boundserror(itr, N)
    return @inbounds constructor_from_tuple(output_type)(
        unrolled_map_into_tuple(StaticOneTo(N)) do n
            Base.@_propagate_inbounds_meta
            generic_getindex(itr, n)
        end,
    )
end
# Here and in unrolled_drop_into, the items are sliced before the names, so that
# an out-of-range N throws a BoundsError for itr rather than for names.
Base.@propagate_inbounds function unrolled_take_into(
    ::Type{NamedTuple{names}},
    itr,
    ::Val{N},
) where {names, N}
    items = unrolled_take_into(Tuple, itr, Val(N))
    return NamedTuple{unrolled_take(names, Val(N))}(items)
end

"""
    unrolled_take(itr, ::Val{N})

Return a container with the first `N` items of `itr`, as an analogue of
`itr[1:N]` with a compile-time constant `N`. Throws a `BoundsError` unless
`0 ≤ N ≤ length(itr)`.

For a [`StaticOneTo`](@ref), the result is `StaticOneTo(N)`.

# Examples
```julia
unrolled_take((a = 10, b = 20, c = 30), Val(2)) # (a = 10, b = 20)
unrolled_take(StaticOneTo(5), Val(3))           # StaticOneTo{3}()
```

See also [`unrolled_drop`](@ref), [`unrolled_partition`](@ref).
"""
Base.@propagate_inbounds unrolled_take(itr, val_N) =
    unrolled_take_into(inferred_output_type(itr), itr, val_N)

Base.@propagate_inbounds function unrolled_drop_into(
    output_type,
    itr,
    ::Val{N},
) where {N}
    @boundscheck (N < 0 || N > length(itr)) && Base.throw_boundserror(itr, N)
    return @inbounds constructor_from_tuple(output_type)(
        unrolled_map_into_tuple(StaticOneTo(length(itr) - N)) do n
            Base.@_propagate_inbounds_meta
            generic_getindex(itr, N + n)
        end,
    )
end
Base.@propagate_inbounds function unrolled_drop_into(
    ::Type{NamedTuple{names}},
    itr,
    ::Val{N},
) where {names, N}
    items = unrolled_drop_into(Tuple, itr, Val(N))
    return NamedTuple{unrolled_drop(names, Val(N))}(items)
end

"""
    unrolled_drop(itr, ::Val{N})

Return a container with all but the first `N` items of `itr`, as an analogue of
`itr[(N + 1):end]` with a compile-time constant `N`. Throws a `BoundsError`
unless `0 ≤ N ≤ length(itr)`.

# Examples
```julia
unrolled_drop((a = 10, b = 20, c = 30), Val(1)) # (b = 20, c = 30)
unrolled_drop((1, 2, 3, 4), Val(2))             # (3, 4)
```

See also [`unrolled_take`](@ref), [`unrolled_partition`](@ref).
"""
Base.@propagate_inbounds unrolled_drop(itr, val_N) =
    unrolled_drop_into(inferred_output_type(itr), itr, val_N)

Base.@propagate_inbounds function unrolled_setindex_into(
    output_type,
    itr,
    item,
    ::Val{N},
) where {N}
    @boundscheck (N < 1 || N > length(itr)) && Base.throw_boundserror(itr, N)
    return @inbounds constructor_from_tuple(output_type)(
        unrolled_map_into_tuple(static_range(itr)) do n
            Base.@_propagate_inbounds_meta
            n == N ? item : generic_getindex(itr, n)
        end,
    )
end

"""
    unrolled_setindex(itr, item, ::Val{N})

Return a copy of `itr` whose `N`-th item is `item`, as an analogue of
`Base.setindex` with a compile-time constant `N`. Throws a `BoundsError` unless
`1 ≤ N ≤ length(itr)`.

# Examples
```julia
unrolled_setindex((a = 1, b = 2, c = 3), 10, Val(2)) # (a = 1, b = 10, c = 3)
```

See also [`unrolled_insert`](@ref).
"""
Base.@propagate_inbounds unrolled_setindex(itr, item, val_N) =
    unrolled_setindex_into(inferred_output_type(itr, item), itr, item, val_N)

Base.@propagate_inbounds function unrolled_insert_into(
    output_type,
    itr,
    item,
    ::Val{N},
) where {N}
    @boundscheck (N < 1 || N > length(itr) + 1) &&
                 Base.throw_boundserror(itr, N)
    return @inbounds constructor_from_tuple(output_type)(
        unrolled_map_into_tuple(StaticOneTo(length(itr) + 1)) do n
            Base.@_propagate_inbounds_meta
            n == N ? item : generic_getindex(itr, n < N ? n : n - 1)
        end,
    )
end

"""
    unrolled_insert(itr, item, ::Val{N})

Return a container with `item` inserted into `itr` at index `N`, as a
non-mutating analogue of `insert!` with a compile-time constant `N`. Throws a
`BoundsError` unless `1 ≤ N ≤ length(itr) + 1`.

# Examples
```julia
unrolled_insert((10, 20, 30), 99, Val(2)) # (10, 99, 20, 30)
```

See also [`unrolled_setindex`](@ref), [`unrolled_push`](@ref).
"""
Base.@propagate_inbounds unrolled_insert(itr, item, val_N) =
    unrolled_insert_into(inferred_output_type(itr, item), itr, item, val_N)

"""
    unrolled_map(f, itrs...)

Apply `f` to corresponding items of `itrs`, as an analogue of `map`. The result
has `length(zip(itrs...))` items.

# Examples
```julia
unrolled_map(x -> 2x, (a = 1, b = 2))    # (a = 2, b = 4)
unrolled_map(+, (1, 2, 3), (10, 20, 30)) # (11, 22, 33)
```

See also [`unrolled_foreach`](@ref), [`unrolled_mapreduce`](@ref),
[`unrolled_flatmap`](@ref).
"""
Base.@propagate_inbounds unrolled_map(f::F, itr) where {F} =
    unrolled_map_into(inferred_output_type(Iterators.map(f, itr)), f, itr)
Base.@propagate_inbounds unrolled_map(f::F, itrs...) where {F} =
    unrolled_map(splat_call(f), zip(itrs...))

# Fast paths for common container types and small tuples, which skip the lazy
# wrappers and the output type computation of the generic methods.
Base.@propagate_inbounds unrolled_map(f::F, itr::Tuple) where {F} =
    _unrolled_map(Val(length(itr)), f, itr)
Base.@propagate_inbounds unrolled_map(f::F, ::Tuple{}) where {F} = ()
Base.@propagate_inbounds unrolled_map(f::F, itr::Tuple{Any}) where {F} =
    (f(getfield(itr, 1)),)
Base.@propagate_inbounds unrolled_map(f::F, itr::Tuple{Any, Any}) where {F} =
    (f(getfield(itr, 1)), f(getfield(itr, 2)))
Base.@propagate_inbounds unrolled_map(
    f::F,
    itr::Tuple{Any, Any, Any},
) where {F} = (f(getfield(itr, 1)), f(getfield(itr, 2)), f(getfield(itr, 3)))
Base.@propagate_inbounds unrolled_map(f::F, ::Tuple{}, ::Tuple{}) where {F} = ()
Base.@propagate_inbounds unrolled_map(
    f::F,
    itr1::Tuple{Any},
    itr2::Tuple{Any},
) where {F} = (f(getfield(itr1, 1), getfield(itr2, 1)),)
Base.@propagate_inbounds unrolled_map(
    f::F,
    itr1::Tuple{Any, Any},
    itr2::Tuple{Any, Any},
) where {F} = (
    f(getfield(itr1, 1), getfield(itr2, 1)),
    f(getfield(itr1, 2), getfield(itr2, 2)),
)
Base.@propagate_inbounds unrolled_map(
    f::F,
    itr1::Tuple{Any, Any, Any},
    itr2::Tuple{Any, Any, Any},
) where {F} = (
    f(getfield(itr1, 1), getfield(itr2, 1)),
    f(getfield(itr1, 2), getfield(itr2, 2)),
    f(getfield(itr1, 3), getfield(itr2, 3)),
)
Base.@propagate_inbounds unrolled_map(
    f::F,
    itr::Iterators.Zip{<:Tuple{Vararg{Tuple}}},
) where {F} = _unrolled_map(Val(length(itr)), f, itr)
Base.@propagate_inbounds unrolled_map(
    f::F,
    nt::NamedTuple{names},
) where {F, names} = NamedTuple{names}(unrolled_map(f, named_tuple_values(nt)))
Base.@propagate_inbounds unrolled_map(
    f::F,
    nt1::NamedTuple{names},
    nt2::NamedTuple{names},
) where {F, names} = NamedTuple{names}(
    unrolled_map(f, named_tuple_values(nt1), named_tuple_values(nt2)),
)
Base.@propagate_inbounds unrolled_map(f::F, r::StaticOneTo) where {F} =
    _unrolled_map(Val(length(r)), f, r)

"""
    unrolled_any(itr)
    unrolled_any(f, itr)

Return whether any item of `itr` (or any value of `f(item)`) is `true`, as an
analogue of `any`. Returns `false` for an empty `itr`, and stops evaluating at
the first `true`.

# Examples
```julia
unrolled_any((false, true, false)) # true
unrolled_any(iseven, (1, 3, 4, 7)) # true
```

See also [`unrolled_all`](@ref), [`unrolled_in`](@ref),
[`unrolled_count`](@ref).
"""
Base.@propagate_inbounds unrolled_any(itr) = unrolled_any(identity, itr)
Base.@propagate_inbounds unrolled_any(f::F, itr) where {F} =
    _unrolled_any(Val(length(itr)), f, itr)

"""
    unrolled_all(itr)
    unrolled_all(f, itr)

Return whether every item of `itr` (or every value of `f(item)`) is `true`, as
an analogue of `all`. Returns `true` for an empty `itr`, and stops evaluating
at the first `false`.

# Examples
```julia
unrolled_all((true, true, false)) # false
unrolled_all(isodd, (1, 3, 5))    # true
```

See also [`unrolled_any`](@ref), [`unrolled_allequal`](@ref),
[`unrolled_allunique`](@ref).
"""
Base.@propagate_inbounds unrolled_all(itr) = unrolled_all(identity, itr)
Base.@propagate_inbounds unrolled_all(f::F, itr) where {F} =
    _unrolled_all(Val(length(itr)), f, itr)

"""
    unrolled_foreach(f, itrs...)

Call `f` on corresponding items of `itrs` for its side effects and return
`nothing`, as an analogue of `foreach`. Stops after `length(zip(itrs...))`
items.

# Examples
```julia
acc = Ref(0)
unrolled_foreach(x -> (acc[] += x), (1, 2, 3)) # acc[] == 6
```

See also [`unrolled_map`](@ref).
"""
Base.@propagate_inbounds unrolled_foreach(f::F, itr) where {F} =
    _unrolled_foreach(Val(length(itr)), f, itr)
Base.@propagate_inbounds unrolled_foreach(f::F, itrs...) where {F} =
    unrolled_foreach(splat_call(f), zip(itrs...))

Base.@propagate_inbounds unrolled_foreach(
    f::F,
    ::Tuple{},
    ::Tuple{},
) where {F} = nothing
Base.@propagate_inbounds function unrolled_foreach(
    f::F,
    itr1::Tuple{Any},
    itr2::Tuple{Any},
) where {F}
    f(getfield(itr1, 1), getfield(itr2, 1))
    return nothing
end
Base.@propagate_inbounds function unrolled_foreach(
    f::F,
    itr1::Tuple{Any, Any},
    itr2::Tuple{Any, Any},
) where {F}
    f(getfield(itr1, 1), getfield(itr2, 1))
    f(getfield(itr1, 2), getfield(itr2, 2))
    return nothing
end
Base.@propagate_inbounds function unrolled_foreach(
    f::F,
    itr1::Tuple{Any, Any, Any},
    itr2::Tuple{Any, Any, Any},
) where {F}
    f(getfield(itr1, 1), getfield(itr2, 1))
    f(getfield(itr1, 2), getfield(itr2, 2))
    f(getfield(itr1, 3), getfield(itr2, 3))
    return nothing
end

"""
    unrolled_reduce(op, itr, [init])
    unrolled_reduce(op, itr; [init])

Reduce `itr` from left to right with the binary operator `op`, as an analogue of
`foldl`. The initial value `init` can be passed positionally or as a keyword
argument; without it, an empty `itr` throws an error.

# Examples
```julia
unrolled_reduce(+, (1, 2, 3, 4))         # 10
unrolled_reduce(+, (), 0)                # 0
unrolled_reduce(+, (1, 2, 3); init = 10) # 16
```

See also [`unrolled_mapreduce`](@ref), [`unrolled_accumulate`](@ref).
"""
Base.@propagate_inbounds unrolled_reduce(op::O, itr, init) where {O} =
    _unrolled_mapreduce(Val(length(itr)), identity, op, itr, init)
# A StaticOneTo has its length in its type, so its reduction is unrolled in this
# one method instance.
@generated function unrolled_reduce(op, itr::StaticOneTo{N}, init) where {N}
    N == 0 && return quote
        Base.@_propagate_inbounds_meta
        return empty_reduction_value(init)
    end
    return quote
        Base.@_propagate_inbounds_meta
        value_1 = first_mapreduce_value(identity, op, itr, init)
        Base.Cartesian.@nexprs $(N - 1) n ->
            (value_{n + 1} = op(value_n, generic_getindex(itr, n + 1)))
        return $(Symbol(:value_, N))
    end
end
Base.@propagate_inbounds unrolled_reduce(
    op::O,
    itr;
    init = NoInit(),
) where {O} = unrolled_reduce(op, itr, init)

"""
    unrolled_mapreduce(f, op, itrs...; [init])

Apply `f` to corresponding items of `itrs` and reduce the results from left to
right with `op`, as an analogue of `mapreduce`. Without `init`, an empty
`zip(itrs...)` throws an error.

# Examples
```julia
unrolled_mapreduce(abs2, +, (1, 2, 3))               # 14
unrolled_mapreduce(*, +, (1, 2), (10, 20); init = 5) # 55
```

See also [`unrolled_reduce`](@ref), [`unrolled_map`](@ref),
[`unrolled_sum`](@ref).
"""
Base.@propagate_inbounds unrolled_mapreduce(
    f::F,
    op::O,
    itr;
    init = NoInit(),
) where {F, O} = _unrolled_mapreduce(Val(length(itr)), f, op, itr, init)
Base.@propagate_inbounds unrolled_mapreduce(
    f::F,
    op::O,
    itrs...;
    init = NoInit(),
) where {F, O} = _unrolled_mapreduce(
    Val(length(zip(itrs...))),
    splat_call(f),
    op,
    zip(itrs...),
    init,
)

# Internal calls use this method to skip the keyword-argument method of
# unrolled_mapreduce, which is one more method for the compiler to infer.
Base.@propagate_inbounds _unrolled_mapreduce(
    f::F,
    op::O,
    itr,
    init = NoInit(),
) where {F, O} = _unrolled_mapreduce(Val(length(itr)), f, op, itr, init)

Base.@propagate_inbounds unrolled_accumulate_into_tuple(
    op::O,
    itr,
    init,
) where {O} = _unrolled_accumulate(Val(length(itr)), op, itr, init)
Base.@propagate_inbounds unrolled_accumulate_into(
    output_type,
    op::O,
    itr,
    init,
) where {O} = constructor_from_tuple(output_type)(
    unrolled_accumulate_into_tuple(op, itr, init),
)

"""
    unrolled_accumulate(op, itr, [init])
    unrolled_accumulate(op, itr; [init])

Return the running reduction of `itr` from left to right with `op`, as an
analogue of `accumulate`. The initial value `init` can be passed positionally or
as a keyword argument.

# Examples
```julia
unrolled_accumulate(+, (a = 1, b = 2, c = 3)) # (a = 1, b = 3, c = 6)
unrolled_accumulate(+, (1, 2, 3), 10)         # (11, 13, 16)
```

See also [`unrolled_cumsum`](@ref), [`unrolled_cumprod`](@ref),
[`unrolled_reduce`](@ref).
"""
Base.@propagate_inbounds unrolled_accumulate(
    op::O,
    itr::Tuple,
    init,
) where {O} = _unrolled_accumulate(Val(length(itr)), op, itr, init)
Base.@propagate_inbounds unrolled_accumulate(op::O, itr, init) where {O} =
    unrolled_accumulate_into(
        unrolled_accumulate_output_type(op, itr, init),
        op,
        itr,
        init,
    )
Base.@propagate_inbounds unrolled_accumulate(
    op::O,
    itr;
    init = NoInit(),
) where {O} = unrolled_accumulate(op, itr, init)

# The unrolled_ifelse function is for internal use, and it is not exported.
# With one iterator as an argument, it is similar to
# f(itr[1]) ? get_if(itr[1]) : f(itr[2]) ? get_if(itr[2]) ... : get_else().
# With two iterators as arguments, it is similar to
# f(itr1[1]) ? get_if(itr2[1]) : f(itr1[2]) ? get_if(itr2[2]) ... : get_else().
# When f compares a constant isbits value computed from each item against a
# non-constant isbits value (as in unrolled_applyat), unrolled_ifelse is
# optimized into a switch instruction during LLVM code generation.
Base.@propagate_inbounds unrolled_ifelse(
    f::F,
    get_if::I,
    get_else::E,
    itr,
    itrs...,
) where {F, I, E} =
    _unrolled_ifelse(Val(length(itr)), f, get_if, get_else, itr, itrs...)

##
## Unrolled functions without any analogues in Base
##

"""
    unrolled_applyat(f, n, itrs...)

Return `f(itr1[n], itr2[n], ...)` for a run-time index `n`, with a separate
branch for every index in `1:length(zip(itrs...))`. Throws a `BoundsError` when
`n` is outside that range.

Each branch is compiled for the types of the items at its index, so the result
is type-stable for heterogeneous `itrs` when `f` returns the same type for
every index. The branches compile to a `switch` instruction.

# Examples
```julia
unrolled_applyat(Float64, 2, (1, 2.0, 3.0f0)) # 2.0
```

See also [`unrolled_argfirst`](@ref), [`unrolled_findfirst`](@ref).
"""
Base.@propagate_inbounds unrolled_applyat(f::F, n, itr) where {F} =
    unrolled_ifelse(
        ==(n),
        f,
        () -> Base.throw_boundserror(itr, n),
        static_range(itr),
        itr,
    )
Base.@propagate_inbounds unrolled_applyat(f::F, n, itrs...) where {F} =
    unrolled_applyat(splat_call(f), n, zip(itrs...))

##
## Unrolled analogues of functions from base/operators.jl and base/set.jl
##

# Using === instead of == or isequal improves type stability for singletons.

"""
    unrolled_in(item, itr)

Return whether `item` is `===` to an item of `itr`, as an analogue of `in`.
Comparing with `===` keeps the result inferrable for singletons.

# Examples
```julia
unrolled_in(:b, (:a, :b, :c)) # true
unrolled_in(2, (1, 2.0, 3))   # false, since 2 !== 2.0
```

See also [`unrolled_any`](@ref).
"""
Base.@propagate_inbounds unrolled_in(item, itr) =
    unrolled_any(Base.Fix1(===, item), itr)

# Like unrolled_filter, unrolled_unique flattens a Tuple of empty or
# singleton Tuples with unrolled_flatmap_into. An item is kept when no
# preceding item has the same value of f, which requires quadratically many
# comparisons. Every comparison uses the same full-length range with a guard
# on the index, since a range like StaticOneTo(n - 1) would need constant
# propagation of n through the closure to have an inferrable type, which
# cannot be relied on across Julia versions.
# The values of f are computed lazily for singleton functions, whose calls can
# be constant folded, and once per item for all other callables (e.g., stateful
# structs), whose calls may be expensive or have side effects.
Base.@propagate_inbounds mapped_values(f::F, itr) where {F} =
    Base.issingletontype(F) ? Iterators.map(f, itr) :
    unrolled_map_into_tuple(f, itr)

Base.@propagate_inbounds is_first_occurrence(values, n) =
    unrolled_all(static_range(values)) do m
        Base.@_propagate_inbounds_meta
        m >= n || generic_getindex(values, m) !== generic_getindex(values, n)
    end

"""
    unrolled_unique(itr)
    unrolled_unique(f, itr)

Return a container with the items of `itr` whose values of `f(item)` (or the
items themselves) do not appear earlier in `itr`, compared with `===`, as an
analogue of `unique`. A singleton `f` is called repeatedly and constant folded;
any other callable is called once per item.

The number of items in the result depends on the values of `f`, so the result
is only inferrable when those values are known during compilation, as they are
for singleton items and for constant-folded `f`.

# Examples
```julia
unrolled_unique((:a, :b, :a, :c))       # (:a, :b, :c)
unrolled_unique(abs, (1, -1, 2, -2, 3)) # (1, 2, 3)
```

See also [`unrolled_allunique`](@ref), [`unrolled_filter`](@ref).
"""
Base.@propagate_inbounds unrolled_unique(itr) = unrolled_unique(identity, itr)
Base.@propagate_inbounds unrolled_unique(f::F, itr) where {F} =
    unrolled_unique_into(inferred_output_type(itr), f, itr)
Base.@propagate_inbounds function unrolled_unique_into(
    output_type,
    f::F,
    itr,
) where {F}
    f_values = mapped_values(f, itr)
    return unrolled_flatmap_into(output_type, static_range(itr)) do n
        Base.@_propagate_inbounds_meta
        is_first_occurrence(f_values, n) ? (generic_getindex(itr, n),) : ()
    end
end

"""
    unrolled_allunique(itr)
    unrolled_allunique(f, itr)

Return whether the values of `f(item)` (or the items themselves) are pairwise
distinct under `===`, as an analogue of `allunique`.

# Examples
```julia
unrolled_allunique((:a, :b, :c))    # true
unrolled_allunique(abs, (1, -1, 2)) # false
```

See also [`unrolled_unique`](@ref), [`unrolled_allequal`](@ref).
"""
Base.@propagate_inbounds unrolled_allunique(itr) =
    unrolled_allunique(identity, itr)
Base.@propagate_inbounds function unrolled_allunique(f::F, itr) where {F}
    f_values = mapped_values(f, itr)
    return unrolled_all(static_range(itr)) do n
        Base.@_propagate_inbounds_meta
        is_first_occurrence(f_values, n)
    end
end

"""
    unrolled_allequal(itr)
    unrolled_allequal(f, itr)

Return whether all values of `f(item)` (or all items) are `===` to the first
one, as an analogue of `allequal`. Returns `true` when `length(itr) ≤ 1`.

# Examples
```julia
unrolled_allequal((2, 2, 2))        # true
unrolled_allequal(abs, (-3, 3, -3)) # true
```

See also [`unrolled_allunique`](@ref).
"""
Base.@propagate_inbounds unrolled_allequal(itr) =
    unrolled_allequal(identity, itr)
Base.@propagate_inbounds function unrolled_allequal(f::F, itr) where {F}
    length(itr) <= 1 && return true
    f_first = f(generic_getindex(itr, 1))
    return unrolled_all(StaticOneTo(length(itr) - 1)) do n
        Base.@_propagate_inbounds_meta
        f(generic_getindex(itr, n + 1)) === f_first
    end
end
# Each item of a Tuple after the first is compared with the first.
Base.@propagate_inbounds function unrolled_allequal(f::F, itr::Tuple) where {F}
    length(itr) <= 1 && return true
    f_first = f(getfield(itr, 1))
    return unrolled_all(Base.tail(itr)) do item
        Base.@_propagate_inbounds_meta
        f(item) === f_first
    end
end

##
## Unrolled analogues of functions from base/reduce.jl and base/accumulate.jl
##

"""
    unrolled_sum(itr; [init])
    unrolled_sum(f, itr; [init])

Return the sum of the items of `itr` (or of the values of `f(item)`), as an
analogue of `sum`. The sum starts from `init` when it is given; an empty `itr`
sums to `init`, or to `0` without it. As in `sum`, `Bool`s and signed (unsigned)
integers narrower than `Int` are added as `Int`s (`UInt`s).

# Examples
```julia
unrolled_sum((1, 2, 3, 4))              # 10
unrolled_sum(abs2, (1, 2, 3); init = 5) # 19
unrolled_sum(Int8.((100, 100)))         # 200
```

See also [`unrolled_prod`](@ref), [`unrolled_cumsum`](@ref),
[`unrolled_count`](@ref).
"""
Base.@propagate_inbounds unrolled_sum(itr; init = NoInit()) =
    _unrolled_sum(identity, itr, init)
Base.@propagate_inbounds unrolled_sum(f::F, itr; init = NoInit()) where {F} =
    _unrolled_sum(f, itr, init)
Base.@propagate_inbounds _unrolled_sum(f::F, itr, init) where {F} =
    isempty(itr) ? (init isa NoInit ? 0 : init) :
    _unrolled_mapreduce(f, Base.add_sum, itr, init)

"""
    unrolled_prod(itr; [init])
    unrolled_prod(f, itr; [init])

Return the product of the items of `itr` (or of the values of `f(item)`), as an
analogue of `prod`. The product starts from `init` when it is given; an empty
`itr` multiplies to `init`, or to `1` without it. As in `prod`, signed
(unsigned) integers narrower than `Int` are multiplied as `Int`s (`UInt`s).

# Examples
```julia
unrolled_prod((2, 3, 4))              # 24
unrolled_prod(abs, (-2, 3); init = 2) # 12
```

See also [`unrolled_sum`](@ref), [`unrolled_cumprod`](@ref).
"""
Base.@propagate_inbounds unrolled_prod(itr; init = NoInit()) =
    _unrolled_prod(identity, itr, init)
Base.@propagate_inbounds unrolled_prod(f::F, itr; init = NoInit()) where {F} =
    _unrolled_prod(f, itr, init)
Base.@propagate_inbounds _unrolled_prod(f::F, itr, init) where {F} =
    isempty(itr) ? (init isa NoInit ? 1 : init) :
    _unrolled_mapreduce(f, Base.mul_prod, itr, init)

"""
    unrolled_cumsum(itr)
    unrolled_cumsum(f, itr)

Return the running sums of the items of `itr` (or of the values of `f(item)`),
as an analogue of `cumsum`. As in `cumsum`, `Bool`s and signed (unsigned)
integers narrower than `Int` are added as `Int`s (`UInt`s), so the running sums
of a `StaticBitVector` are a `Tuple` of `Int`s.

# Examples
```julia
unrolled_cumsum((a = 1, b = 2, c = 3)) # (a = 1, b = 3, c = 6)
unrolled_cumsum(abs, (-1, -2, 3))      # (1, 3, 6)
unrolled_cumsum((true, true, true))    # (1, 2, 3)
```

See also [`unrolled_cumprod`](@ref), [`unrolled_accumulate`](@ref).
"""
Base.@propagate_inbounds unrolled_cumsum(itr) =
    unrolled_accumulate(Base.add_sum, itr, NoInit())
Base.@propagate_inbounds unrolled_cumsum(f::F, itr) where {F} =
    unrolled_accumulate(Base.add_sum, Iterators.map(f, itr), NoInit())

"""
    unrolled_cumprod(itr)
    unrolled_cumprod(f, itr)

Return the running products of the items of `itr` (or of the values of
`f(item)`), as an analogue of `cumprod`. As in `cumprod`, signed (unsigned)
integers narrower than `Int` are multiplied as `Int`s (`UInt`s), and the running
products of a `StaticBitVector` are a `StaticBitVector`.

# Examples
```julia
unrolled_cumprod((2, 3, 4))        # (2, 6, 24)
unrolled_cumprod(abs, (-2, -3, 4)) # (2, 6, 24)
```

See also [`unrolled_cumsum`](@ref), [`unrolled_accumulate`](@ref).
"""
Base.@propagate_inbounds unrolled_cumprod(itr) =
    unrolled_accumulate(Base.mul_prod, itr, NoInit())
Base.@propagate_inbounds unrolled_cumprod(f::F, itr) where {F} =
    unrolled_accumulate(Base.mul_prod, Iterators.map(f, itr), NoInit())

"""
    unrolled_count(itr)
    unrolled_count(f, itr)

Return the number of items of `itr` for which `f(item)` (or the item itself) is
`true`, as an analogue of `count`. The result is always an `Int`.

# Examples
```julia
unrolled_count((true,))              # 1
unrolled_count(iseven, (1, 2, 4, 5)) # 2
```

See also [`unrolled_sum`](@ref), [`unrolled_any`](@ref).
"""
Base.@propagate_inbounds unrolled_count(itr) = unrolled_count(identity, itr)
Base.@propagate_inbounds unrolled_count(f::F, itr) where {F} =
    _unrolled_sum(Int ⋅ Bool ⋅ f, itr, NoInit())

"""
    unrolled_maximum(itr)
    unrolled_maximum(f, itr)

Return the largest item of `itr` (or the largest value of `f(item)`) under
`max`, as an analogue of `maximum`. An empty `itr` throws an error.

# Examples
```julia
unrolled_maximum((3, 1, 4, 2))     # 4
unrolled_maximum(abs, (-5, 2, -3)) # 5
```

See also [`unrolled_minimum`](@ref), [`unrolled_extrema`](@ref),
[`unrolled_findmax`](@ref).
"""
Base.@propagate_inbounds unrolled_maximum(itr) = unrolled_maximum(identity, itr)
Base.@propagate_inbounds unrolled_maximum(f::F, itr) where {F} =
    _unrolled_mapreduce(f, max, itr)

"""
    unrolled_minimum(itr)
    unrolled_minimum(f, itr)

Return the smallest item of `itr` (or the smallest value of `f(item)`) under
`min`, as an analogue of `minimum`. An empty `itr` throws an error.

# Examples
```julia
unrolled_minimum((3, 1, 4, 2))     # 1
unrolled_minimum(abs, (-5, 2, -3)) # 2
```

See also [`unrolled_maximum`](@ref), [`unrolled_extrema`](@ref),
[`unrolled_findmin`](@ref).
"""
Base.@propagate_inbounds unrolled_minimum(itr) = unrolled_minimum(identity, itr)
Base.@propagate_inbounds unrolled_minimum(f::F, itr) where {F} =
    _unrolled_mapreduce(f, min, itr)

@inline duplicate(x) = (x, x)
@inline extrema_reduction_operator((f_min1, f_max1), (f_min2, f_max2)) =
    (min(f_min1, f_min2), max(f_max1, f_max2))

"""
    unrolled_extrema(itr)
    unrolled_extrema(f, itr)

Return the `Tuple` `(minimum, maximum)` of the items of `itr` (or of the values
of `f(item)`), as an analogue of `extrema`. Calls `f` once per item, and throws
an error for an empty `itr`.

# Examples
```julia
unrolled_extrema((3, 1, 4, 2))     # (1, 4)
unrolled_extrema(abs, (-5, 2, -3)) # (2, 5)
```

See also [`unrolled_minimum`](@ref), [`unrolled_maximum`](@ref).
"""
Base.@propagate_inbounds unrolled_extrema(itr) = unrolled_extrema(identity, itr)
Base.@propagate_inbounds unrolled_extrema(f::F, itr) where {F} =
    _unrolled_mapreduce(duplicate ⋅ f, extrema_reduction_operator, itr)

# To match Base.findmax and Base.findmin, the reduction operators compare values
# with isless and isgreater, which order NaN after all other values and missing
# after NaN. This isgreater is equivalent to Base.isgreater, but it is arranged
# so that Julia 1.10 constant folds it for wide heterogeneous inputs with
# constant values (see unrolled_argmin in test/compilation_limits.jl).
@inline isgreater(x, y) =
    isunordered(x) ? isless(x, y) : isunordered(y) || isless(y, x)

@inline findmax_reduction_operator((f_value1, value1), (f_value2, value2)) =
    isless(f_value1, f_value2) ? (f_value2, value2) : (f_value1, value1)

"""
    unrolled_findmax(itr)
    unrolled_findmax(f, itr)

Return the `Tuple` `(value, index)` of the largest value of `f(item)` (or the
largest item) and the index of its first occurrence in `itr`, as an analogue of
`findmax`. Values are ordered with `isless`, so `NaN` and `missing` are
selected over all other values, and `missing` over `NaN`, as in `Base`. An
empty `itr` throws an error.

# Examples
```julia
unrolled_findmax((10, 30, 20))     # (30, 2)
unrolled_findmax(abs, (-4, 2, -4)) # (4, 1)
```

See also [`unrolled_findmin`](@ref), [`unrolled_argmax`](@ref),
[`unrolled_maximum`](@ref).
"""
Base.@propagate_inbounds unrolled_findmax(itr) = unrolled_findmax(identity, itr)
Base.@propagate_inbounds unrolled_findmax(f::F, itr) where {F} =
    _unrolled_mapreduce(findmax_reduction_operator, enumerate(itr)) do (n, item)
        Base.@_propagate_inbounds_meta
        (f(item), n)
    end

@inline findmin_reduction_operator((f_value1, value1), (f_value2, value2)) =
    isgreater(f_value1, f_value2) ? (f_value2, value2) : (f_value1, value1)

"""
    unrolled_findmin(itr)
    unrolled_findmin(f, itr)

Return the `Tuple` `(value, index)` of the smallest value of `f(item)` (or the
smallest item) and the index of its first occurrence in `itr`, as an analogue
of `findmin`. As in `Base`, `NaN` and `missing` are selected over all other
values, and `missing` over `NaN`. An empty `itr` throws an error.

# Examples
```julia
unrolled_findmin((30, 10, 20))    # (10, 2)
unrolled_findmin(abs, (4, -2, 2)) # (2, 2)
```

See also [`unrolled_findmax`](@ref), [`unrolled_argmin`](@ref),
[`unrolled_minimum`](@ref).
"""
Base.@propagate_inbounds unrolled_findmin(itr) = unrolled_findmin(identity, itr)
Base.@propagate_inbounds unrolled_findmin(f::F, itr) where {F} =
    _unrolled_mapreduce(findmin_reduction_operator, enumerate(itr)) do (n, item)
        Base.@_propagate_inbounds_meta
        (f(item), n)
    end

"""
    unrolled_argmax(itr)
    unrolled_argmax(f, itr)

Return the index of the largest item of `itr`, or the item with the largest
value of `f(item)`, as an analogue of `argmax`. Values are ordered as in
[`unrolled_findmax`](@ref), and an empty `itr` throws an error.

# Examples
```julia
unrolled_argmax((10, 30, 20))    # 2
unrolled_argmax(abs, (1, -5, 3)) # -5
```

See also [`unrolled_argmin`](@ref), [`unrolled_findmax`](@ref).
"""
Base.@propagate_inbounds unrolled_argmax(itr) = unrolled_findmax(itr)[2]
Base.@propagate_inbounds unrolled_argmax(f::F, itr) where {F} =
    _unrolled_mapreduce(findmax_reduction_operator, itr) do item
        Base.@_propagate_inbounds_meta
        (f(item), item)
    end[2]

"""
    unrolled_argmin(itr)
    unrolled_argmin(f, itr)

Return the index of the smallest item of `itr`, or the item with the smallest
value of `f(item)`, as an analogue of `argmin`. Values are ordered as in
[`unrolled_findmin`](@ref), and an empty `itr` throws an error.

# Examples
```julia
unrolled_argmin((30, 10, 20))     # 2
unrolled_argmin(abs, (-5, -2, 3)) # -2
```

See also [`unrolled_argmax`](@ref), [`unrolled_findmin`](@ref).
"""
Base.@propagate_inbounds unrolled_argmin(itr) = unrolled_findmin(itr)[2]
Base.@propagate_inbounds unrolled_argmin(f::F, itr) where {F} =
    _unrolled_mapreduce(findmin_reduction_operator, itr) do item
        Base.@_propagate_inbounds_meta
        (f(item), item)
    end[2]

##
## Unrolled analogues of functions from base/arrays.jl
##

"""
    unrolled_findfirst(itr)
    unrolled_findfirst(f, itr)

Return the index of the first item of `itr` for which `f(item)` (or the item
itself) is `true`, or `nothing` if there is none, as an analogue of
`findfirst`.

# Examples
```julia
unrolled_findfirst((false, true, true)) # 2
unrolled_findfirst(iseven, (1, 3, 5))   # nothing
```

See also [`unrolled_findlast`](@ref), [`unrolled_argfirst`](@ref).
"""
Base.@propagate_inbounds unrolled_findfirst(itr) =
    unrolled_findfirst(identity, itr)
Base.@propagate_inbounds unrolled_findfirst(f::F, itr) where {F} =
    unrolled_ifelse(f, identity, Returns(nothing), itr, static_range(itr))

"""
    unrolled_findlast(itr)
    unrolled_findlast(f, itr)

Return the index of the last item of `itr` for which `f(item)` (or the item
itself) is `true`, or `nothing` if there is none, as an analogue of `findlast`.

# Examples
```julia
unrolled_findlast((false, true, true)) # 3
unrolled_findlast(iseven, (2, 4, 5))   # 2
```

See also [`unrolled_findfirst`](@ref), [`unrolled_arglast`](@ref).
"""
Base.@propagate_inbounds unrolled_findlast(itr) =
    unrolled_findlast(identity, itr)
Base.@propagate_inbounds unrolled_findlast(f::F, itr) where {F} =
    unrolled_ifelse(
        f,
        identity,
        Returns(nothing),
        Iterators.reverse(itr),
        Iterators.reverse(static_range(itr)),
    )

"""
    unrolled_argfirst(f, itr)

Return the first item of `itr` for which `f(item)` is `true`, and throw an
error if there is none.

Each item is returned from its own branch, which keeps the result type-stable
for heterogeneous `itr` when the values of `f` are known during compilation.

# Examples
```julia
unrolled_argfirst(x -> x isa Float64, (1, 2.5, 3)) # 2.5
```

See also [`unrolled_arglast`](@ref), [`unrolled_findfirst`](@ref),
[`unrolled_applyat`](@ref).
"""
Base.@propagate_inbounds unrolled_argfirst(f::F, itr) where {F} =
    unrolled_ifelse(
        f,
        identity,
        () -> error("itr does not contain any items for which f(item) is true"),
        itr,
    )

"""
    unrolled_arglast(f, itr)

Return the last item of `itr` for which `f(item)` is `true`, and throw an error
if there is none. Equivalent to `unrolled_argfirst(f, Iterators.reverse(itr))`.

# Examples
```julia
unrolled_arglast(iseven, (2, 4, 5)) # 4
```

See also [`unrolled_argfirst`](@ref), [`unrolled_findlast`](@ref).
"""
Base.@propagate_inbounds unrolled_arglast(f::F, itr) where {F} =
    unrolled_argfirst(f, Iterators.reverse(itr))

# unrolled_filter, unrolled_split, and unrolled_unique select items by
# flattening a Tuple of empty or singleton Tuples with unrolled_flatmap_into.
# Selecting items with a reduction that pushes them into an accumulator would
# change the accumulator's type on every step, which triggers inference's
# recursion-widening heuristics for long or complexly typed iterators, and
# the widened accumulator would require dynamic dispatch and heap allocation,
# neither of which can be compiled for GPUs. With a flattened map, each item
# is mapped to an empty or singleton Tuple based only on that item's type, so
# no recursively growing type is inferred.
# The intermediate iterators are forced to be Tuples with
# unrolled_map_into_tuple, since the output type inferred for a map over
# empty and singleton Tuples is not the output type of the selection (a
# ConditionalOutputType resolves against the first mapped item, which is a
# Tuple rather than an item of the original iterator, and an unconditional
# output type like SVector would need to hold the abstract type of the empty
# and singleton Tuples). The selected items are converted in a single step at
# the end, into the output type inferred from the original iterator. The
# conversion is skipped entirely when that output type is Tuple, since extra
# conversion layers can prevent the result's value from constant folding,
# which is required whenever the result is used as a type parameter (e.g., in
# the Components{T, names} type in ClimaCore).
@inline tuple_into_output_type(::Type{Tuple}, items::Tuple) = items
Base.@propagate_inbounds tuple_into_output_type(output_type, items::Tuple) =
    unrolled_map_into(output_type, identity, items)

Base.@propagate_inbounds unrolled_flatmap_into(
    f::F,
    output_type,
    itr,
) where {F} = tuple_into_output_type(
    output_type,
    unrolled_flatten(unrolled_map_into_tuple(f, itr)),
)

"""
    unrolled_filter(f, itr)

Return a container with the items of `itr` for which `f(item)` is `true`, as an
analogue of `filter`.

The number of items in the result depends on the values of `f`, so the result
is only inferrable when those values are known during compilation. This is the
case for predicates on item types, such as `x -> x isa Int`.

# Examples
```julia
unrolled_filter(x -> x isa Int, (1, 2.0, 3, 4.0)) # (1, 3)
```

See also [`unrolled_split`](@ref), [`unrolled_unique`](@ref).
"""
Base.@propagate_inbounds unrolled_filter(f::F, itr) where {F} =
    unrolled_filter_into(inferred_output_type(itr), f, itr)
Base.@propagate_inbounds unrolled_filter_into(
    output_type,
    f::F,
    itr,
) where {F} = unrolled_flatmap_into(
    item -> (Base.@_propagate_inbounds_meta; f(item) ? (item,) : ()),
    output_type,
    itr,
)

# The values of f are computed only once per item, and they are stored in a
# Tuple of (value, item) pairs so that both parts of the split can read them.
# This also avoids negating f, which is only possible when f is a Function.
"""
    unrolled_split(f, itr)

Return the `Tuple` `(unrolled_filter(f, itr), unrolled_filter(!f, itr))`,
calling `f` once per item. The result is inferrable under the same conditions
as for [`unrolled_filter`](@ref).

# Examples
```julia
unrolled_split(x -> x isa Int, (1, 2.0, 3, 4.0)) # ((1, 3), (2.0, 4.0))
```

See also [`unrolled_filter`](@ref), [`unrolled_partition`](@ref).
"""
Base.@propagate_inbounds function unrolled_split(f::F, itr) where {F}
    pairs = unrolled_map_into_tuple(
        item -> (Base.@_propagate_inbounds_meta; (f(item), item)),
        itr,
    )
    output_type = inferred_output_type(itr)
    return (
        unrolled_flatmap_into(((b, x),) -> b ? (x,) : (), output_type, pairs),
        unrolled_flatmap_into(((b, x),) -> b ? () : (x,), output_type, pairs),
    )
end

##
## Unrolled analogues of functions from base/iterators.jl
##

# The iterators are appended pairwise in a balanced tree, so that each item is
# copied O(log N) times, where a left-to-right reduction copies it O(N) times.
Base.@propagate_inbounds _unrolled_flatten(::Val{1}, ::Val{I}, itr) where {I} =
    generic_getindex(itr, I)
Base.@propagate_inbounds _unrolled_flatten(
    ::Val{1},
    ::Val{I},
    itr::Tuple,
) where {I} = getfield(itr, I)
Base.@propagate_inbounds function _unrolled_flatten(
    ::Val{N},
    ::Val{I},
    itr,
) where {N, I}
    half = N ÷ 2
    return unrolled_append(
        _unrolled_flatten(Val(half), Val(I), itr),
        _unrolled_flatten(Val(N - half), Val(I + half), itr),
    )
end

"""
    unrolled_flatten(itr)

Return a container with the items of the iterators in `itr`, as an analogue of
`Iterators.flatten`. The container type is promoted across the iterators in
`itr`, as in [`unrolled_append`](@ref).

# Examples
```julia
unrolled_flatten(((1, 2), (), (3, 4, 5))) # (1, 2, 3, 4, 5)
```

See also [`unrolled_flatmap`](@ref), [`unrolled_append`](@ref).
"""
Base.@propagate_inbounds function unrolled_flatten(itr)
    if isempty(itr)
        return inferred_empty(itr)
    elseif length(itr) == 1
        return non_lazy_iterator(generic_getindex(itr, 1))
    else
        return _unrolled_flatten(Val(length(itr)), Val(1), itr)
    end
end

"""
    unrolled_flatmap(f, itrs...)

Return `unrolled_flatten(unrolled_map(f, itrs...))`, as an analogue of
`Iterators.flatmap`.

# Examples
```julia
unrolled_flatmap(x -> (x, -x), (1, 2, 3)) # (1, -1, 2, -2, 3, -3)
```

See also [`unrolled_flatten`](@ref), [`unrolled_map`](@ref).
"""
Base.@propagate_inbounds unrolled_flatmap(f::F, itrs...) where {F} =
    unrolled_flatten(unrolled_map(f, itrs...))

# A combination has one item from each iterator, so NamedTuple inputs give
# combinations that are Tuples.
@inline function combination_output_type(itrs...)
    output_type = promoted_output_type(itrs...)
    return output_type <: NamedTuple ? Tuple : output_type
end

# The cumulative lengths are precomputed as a tuple of integers so that each
# item computation only needs to index into a homogeneous integer tuple, which
# is type-stable for any index. Slicing itrs inside the closures would
# instead require constant propagation of itr_index to infer each slice's
# length, which fails on Julia 1.11 and makes the index arithmetic dynamic.
"""
    unrolled_product(itrs...)

Return a `Tuple` with every combination of one item from each of `itrs`, in the
column-major order of `Iterators.product`. The container type of each
combination is promoted across `itrs`, as in [`unrolled_append`](@ref), except
that `NamedTuple`s give `Tuple`s.

# Examples
```julia
unrolled_product((1, 2), (:a, :b)) # ((1, :a), (2, :a), (1, :b), (2, :b))
```

See also [`unrolled_cycle`](@ref).
"""
Base.@propagate_inbounds function unrolled_product(itrs...)
    cumulative_lengths = unrolled_cumprod(length, itrs)
    output_type = combination_output_type(itrs...)
    return unrolled_map_into_tuple(
        StaticOneTo(unrolled_prod(length, itrs)),
    ) do n
        Base.@_propagate_inbounds_meta
        items = unrolled_map_into_tuple(static_range(itrs)) do itr_index
            Base.@_propagate_inbounds_meta
            cur_length = length(itrs[itr_index])
            prev_length =
                itr_index == 1 ? 1 : cumulative_lengths[itr_index - 1]
            item_index = (n - 1) ÷ prev_length % cur_length + 1
            generic_getindex(itrs[itr_index], item_index)
        end
        # Since the iterators are passed as individual arguments, the number of
        # items is limited by the number of argument registers, so we can
        # use constructor_from_tuple and avoid sacrificing compilation time to
        # optimize for low-storage iterators (e.g., by using unrolled_push).
        constructor_from_tuple(output_type)(items)
    end
end

"""
    unrolled_cycle(itr, ::Val{N})

Return a container with the items of `itr` repeated `N` times, as an analogue
of `Iterators.cycle(itr, N)`.

# Examples
```julia
unrolled_cycle((1, 2), Val(3)) # (1, 2, 1, 2, 1, 2)
```

See also [`unrolled_flatten`](@ref), [`unrolled_partition`](@ref).
"""
Base.@propagate_inbounds unrolled_cycle(itr, ::Val{N}) where {N} =
    unrolled_flatten(unrolled_map_into_tuple(Returns(itr), StaticOneTo(N)))

Base.@propagate_inbounds _unrolled_slice(
    itr,
    ::Val{offset},
    ::Val{len},
) where {offset, len} =
    unrolled_drop(unrolled_take(itr, Val(offset + len)), Val(offset))
Base.@propagate_inbounds _unrolled_slice(
    itr::Tuple,
    ::Val{offset},
    ::Val{len},
) where {offset, len} =
    unrolled_map_into_tuple(StaticOneTo(len)) do k
        Base.@_propagate_inbounds_meta
        itr[offset + k]
    end
Base.@propagate_inbounds _unrolled_slice(
    nt::NamedTuple{names},
    ::Val{offset},
    ::Val{len},
) where {names, offset, len} =
    NamedTuple{_unrolled_slice(names, Val(offset), Val(len))}(
        _unrolled_slice(named_tuple_values(nt), Val(offset), Val(len)),
    )

"""
    unrolled_partition(itr, ::Val{N})

Return a `Tuple` of containers with `N` consecutive items of `itr` each, and
fewer in the last one when `N` does not divide `length(itr)`, as an analogue of
`Iterators.partition`.

# Examples
```julia
unrolled_partition((1, 2, 3, 4, 5), Val(2))       # ((1, 2), (3, 4), (5,))
unrolled_partition((a = 1, b = 2, c = 3), Val(2)) # ((a = 1, b = 2), (c = 3,))
```

See also [`unrolled_take`](@ref), [`unrolled_drop`](@ref),
[`unrolled_split`](@ref).
"""
Base.@propagate_inbounds unrolled_partition(itr, ::Val{N}) where {N} =
    unrolled_map_into_tuple(
        StaticOneTo(cld(length(itr), N)),
    ) do partition_number
        Base.@_propagate_inbounds_meta
        first_index = N * (partition_number - 1)
        last_index = min(length(itr), N * partition_number)
        _unrolled_slice(itr, Val(first_index), Val(last_index - first_index))
    end

##
## Additional instructions for compilation
##

# Remove the default recursion limit from every method defined in this module.
# Methods are looked up by the type of their first argument, which finds the
# methods of closures and constructors in addition to those of functions, and
# also finds this module's methods for functions from Base and Core.
@static if hasfield(Method, :recursion_relation)
    world = Base.get_world_counter()
    remove_recursion_limit(first_arg_type) =
        for match in Base._methods_by_ftype(
            Tuple{first_arg_type, Vararg{Any}},
            -1,
            world,
        )
            match.method.module === (@__MODULE__) || continue
            match.method.recursion_relation = Returns(true)
        end
    for name in names(@__MODULE__; all = true)
        value = getproperty(@__MODULE__, name)
        value isa Function && remove_recursion_limit(typeof(value))
        value isa Type && remove_recursion_limit(value)
        value isa Type && remove_recursion_limit(Type{<:value})
    end
    for f in (
        Core.kwcall,
        Base.length,
        Base.firstindex,
        Base.lastindex,
        Base.getindex,
        Base.setindex,
        Base.iterate,
    )
        remove_recursion_limit(typeof(f))
    end
end

end
