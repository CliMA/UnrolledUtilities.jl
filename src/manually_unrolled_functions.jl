# Tuple items are read with getfield, which infers their types without constant
# propagation. Picking the reader in the body keeps generators expandable for
# Tuples of Union items.

Base.@propagate_inbounds _unrolled_map(::Val{0}, f, itr) = ()
Base.@propagate_inbounds _unrolled_map(::Val{1}, f, itr) =
    (f(generic_getindex(itr, 1)),)
Base.@propagate_inbounds _unrolled_map(::Val{2}, f, itr) =
    (f(generic_getindex(itr, 1)), f(generic_getindex(itr, 2)))
Base.@propagate_inbounds _unrolled_map(::Val{3}, f, itr) = (
    f(generic_getindex(itr, 1)),
    f(generic_getindex(itr, 2)),
    f(generic_getindex(itr, 3)),
)
Base.@propagate_inbounds _unrolled_map(::Val{1}, f, itr::Tuple) =
    (f(getfield(itr, 1)),)
Base.@propagate_inbounds _unrolled_map(::Val{2}, f, itr::Tuple) =
    (f(getfield(itr, 1)), f(getfield(itr, 2)))
Base.@propagate_inbounds _unrolled_map(::Val{3}, f, itr::Tuple) =
    (f(getfield(itr, 1)), f(getfield(itr, 2)), f(getfield(itr, 3)))
@generated _unrolled_map(::Val{N}, f, itr) where {N} = quote
    Base.@_propagate_inbounds_meta
    getitem = itr isa Tuple ? getfield : generic_getindex
    return Base.Cartesian.@ntuple $N n -> f(getitem(itr, n))
end

Base.@propagate_inbounds _unrolled_any(::Val{0}, f, itr) = false
Base.@propagate_inbounds _unrolled_any(::Val{1}, f, itr) =
    f(generic_getindex(itr, 1))
Base.@propagate_inbounds _unrolled_any(::Val{2}, f, itr) =
    f(generic_getindex(itr, 1)) || f(generic_getindex(itr, 2))
Base.@propagate_inbounds _unrolled_any(::Val{3}, f, itr) =
    f(generic_getindex(itr, 1)) ||
    f(generic_getindex(itr, 2)) ||
    f(generic_getindex(itr, 3))
Base.@propagate_inbounds _unrolled_any(::Val{1}, f, itr::Tuple) =
    f(getfield(itr, 1))
Base.@propagate_inbounds _unrolled_any(::Val{2}, f, itr::Tuple) =
    f(getfield(itr, 1)) || f(getfield(itr, 2))
Base.@propagate_inbounds _unrolled_any(::Val{3}, f, itr::Tuple) =
    f(getfield(itr, 1)) || f(getfield(itr, 2)) || f(getfield(itr, 3))
@generated _unrolled_any(::Val{N}, f, itr) where {N} = quote
    Base.@_propagate_inbounds_meta
    getitem = itr isa Tuple ? getfield : generic_getindex
    return Base.Cartesian.@nany $N n -> f(getitem(itr, n))
end

Base.@propagate_inbounds _unrolled_all(::Val{0}, f, itr) = true
Base.@propagate_inbounds _unrolled_all(::Val{1}, f, itr) =
    f(generic_getindex(itr, 1))
Base.@propagate_inbounds _unrolled_all(::Val{2}, f, itr) =
    f(generic_getindex(itr, 1)) && f(generic_getindex(itr, 2))
Base.@propagate_inbounds _unrolled_all(::Val{3}, f, itr) =
    f(generic_getindex(itr, 1)) &&
    f(generic_getindex(itr, 2)) &&
    f(generic_getindex(itr, 3))
Base.@propagate_inbounds _unrolled_all(::Val{1}, f, itr::Tuple) =
    f(getfield(itr, 1))
Base.@propagate_inbounds _unrolled_all(::Val{2}, f, itr::Tuple) =
    f(getfield(itr, 1)) && f(getfield(itr, 2))
Base.@propagate_inbounds _unrolled_all(::Val{3}, f, itr::Tuple) =
    f(getfield(itr, 1)) && f(getfield(itr, 2)) && f(getfield(itr, 3))
@generated _unrolled_all(::Val{N}, f, itr) where {N} = quote
    Base.@_propagate_inbounds_meta
    getitem = itr isa Tuple ? getfield : generic_getindex
    return Base.Cartesian.@nall $N n -> f(getitem(itr, n))
end

Base.@propagate_inbounds _unrolled_foreach(::Val{0}, f, itr) = nothing
Base.@propagate_inbounds function _unrolled_foreach(::Val{1}, f, itr)
    f(generic_getindex(itr, 1))
    return nothing
end
Base.@propagate_inbounds function _unrolled_foreach(::Val{2}, f, itr)
    f(generic_getindex(itr, 1))
    f(generic_getindex(itr, 2))
    return nothing
end
Base.@propagate_inbounds function _unrolled_foreach(::Val{3}, f, itr)
    f(generic_getindex(itr, 1))
    f(generic_getindex(itr, 2))
    f(generic_getindex(itr, 3))
    return nothing
end
Base.@propagate_inbounds function _unrolled_foreach(::Val{1}, f, itr::Tuple)
    f(getfield(itr, 1))
    return nothing
end
Base.@propagate_inbounds function _unrolled_foreach(::Val{2}, f, itr::Tuple)
    f(getfield(itr, 1))
    f(getfield(itr, 2))
    return nothing
end
Base.@propagate_inbounds function _unrolled_foreach(::Val{3}, f, itr::Tuple)
    f(getfield(itr, 1))
    f(getfield(itr, 2))
    f(getfield(itr, 3))
    return nothing
end
# Body of a generated method that calls f on the first N items of itr. The
# method's arguments must be named f and itr.
unrolled_foreach_expr(N) = quote
    Base.@_propagate_inbounds_meta
    getitem = itr isa Tuple ? getfield : generic_getindex
    Base.Cartesian.@nexprs $N n -> f(getitem(itr, n))
    return nothing
end
@generated _unrolled_foreach(::Val{N}, f, itr) where {N} =
    unrolled_foreach_expr(N)
# Like zip. The iterators come in one Tuple because inference does not expand
# generated methods with non-concrete Vararg arguments.
@generated _unrolled_foreach_zip(
    ::Val{N},
    f,
    itrs::Tuple{Vararg{Any, M}},
) where {N, M} = quote
    Base.@_propagate_inbounds_meta
    Base.Cartesian.@nexprs $M m -> (
        getitem_m =
            getfield(itrs, m) isa Tuple ? getfield : generic_getindex
    )
    Base.Cartesian.@nexprs $N n ->
        Base.Cartesian.@ncall $M f m -> getitem_m(getfield(itrs, m), n)
    return nothing
end

Base.@propagate_inbounds _unrolled_mapreduce(::Val{0}, f, op, itr, init) =
    empty_reduction_value(init)
Base.@propagate_inbounds _unrolled_mapreduce(::Val{1}, f, op, itr, init) =
    first_mapreduce_value(f, op, itr, init)
Base.@propagate_inbounds _unrolled_mapreduce(::Val{2}, f, op, itr, init) =
    op(first_mapreduce_value(f, op, itr, init), f(generic_getindex(itr, 2)))
Base.@propagate_inbounds _unrolled_mapreduce(::Val{3}, f, op, itr, init) = op(
    op(first_mapreduce_value(f, op, itr, init), f(generic_getindex(itr, 2))),
    f(generic_getindex(itr, 3)),
)
Base.@propagate_inbounds _unrolled_mapreduce(
    ::Val{2},
    f,
    op,
    itr::Tuple,
    init,
) = op(first_mapreduce_value(f, op, itr, init), f(getfield(itr, 2)))
Base.@propagate_inbounds _unrolled_mapreduce(
    ::Val{3},
    f,
    op,
    itr::Tuple,
    init,
) = op(
    op(first_mapreduce_value(f, op, itr, init), f(getfield(itr, 2))),
    f(getfield(itr, 3)),
)
@generated _unrolled_mapreduce(::Val{N}, f, op, itr, init) where {N} = quote
    Base.@_propagate_inbounds_meta
    getitem = itr isa Tuple ? getfield : generic_getindex
    value_1 = first_mapreduce_value(f, op, itr, init)
    Base.Cartesian.@nexprs $(N - 1) n ->
        (value_{n + 1} = op(value_n, f(getitem(itr, n + 1))))
    return $(Symbol(:value_, N))
end

Base.@propagate_inbounds _unrolled_accumulate(::Val{0}, op, itr, init) = ()
Base.@propagate_inbounds function _unrolled_accumulate(::Val{1}, op, itr, init)
    value_1 = first_mapreduce_value(identity, op, itr, init)
    return (value_1,)
end
Base.@propagate_inbounds function _unrolled_accumulate(::Val{2}, op, itr, init)
    value_1 = first_mapreduce_value(identity, op, itr, init)
    value_2 = op(value_1, generic_getindex(itr, 2))
    return (value_1, value_2)
end
Base.@propagate_inbounds function _unrolled_accumulate(::Val{3}, op, itr, init)
    value_1 = first_mapreduce_value(identity, op, itr, init)
    value_2 = op(value_1, generic_getindex(itr, 2))
    value_3 = op(value_2, generic_getindex(itr, 3))
    return (value_1, value_2, value_3)
end
Base.@propagate_inbounds function _unrolled_accumulate(
    ::Val{2},
    op,
    itr::Tuple,
    init,
)
    value_1 = first_mapreduce_value(identity, op, itr, init)
    value_2 = op(value_1, getfield(itr, 2))
    return (value_1, value_2)
end
Base.@propagate_inbounds function _unrolled_accumulate(
    ::Val{3},
    op,
    itr::Tuple,
    init,
)
    value_1 = first_mapreduce_value(identity, op, itr, init)
    value_2 = op(value_1, getfield(itr, 2))
    value_3 = op(value_2, getfield(itr, 3))
    return (value_1, value_2, value_3)
end
@generated _unrolled_accumulate(::Val{N}, op, itr, init) where {N} = quote
    Base.@_propagate_inbounds_meta
    getitem = itr isa Tuple ? getfield : generic_getindex
    value_1 = first_mapreduce_value(identity, op, itr, init)
    Base.Cartesian.@nexprs $(N - 1) n ->
        (value_{n + 1} = op(value_n, getitem(itr, n + 1)))
    return Base.Cartesian.@ntuple $N n -> value_n
end

Base.@propagate_inbounds _unrolled_ifelse(::Val{0}, f, get_if, get_else, itr) =
    get_else()
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{1},
    f,
    get_if,
    get_else,
    itr,
)
    item_1 = generic_getindex(itr, 1)
    f(item_1) && return get_if(item_1)
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{2},
    f,
    get_if,
    get_else,
    itr,
)
    item_1 = generic_getindex(itr, 1)
    f(item_1) && return get_if(item_1)
    item_2 = generic_getindex(itr, 2)
    f(item_2) && return get_if(item_2)
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{3},
    f,
    get_if,
    get_else,
    itr,
)
    item_1 = generic_getindex(itr, 1)
    f(item_1) && return get_if(item_1)
    item_2 = generic_getindex(itr, 2)
    f(item_2) && return get_if(item_2)
    item_3 = generic_getindex(itr, 3)
    f(item_3) && return get_if(item_3)
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{1},
    f,
    get_if,
    get_else,
    itr::Tuple,
)
    item_1 = getfield(itr, 1)
    f(item_1) && return get_if(item_1)
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{2},
    f,
    get_if,
    get_else,
    itr::Tuple,
)
    item_1 = getfield(itr, 1)
    f(item_1) && return get_if(item_1)
    item_2 = getfield(itr, 2)
    f(item_2) && return get_if(item_2)
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{3},
    f,
    get_if,
    get_else,
    itr::Tuple,
)
    item_1 = getfield(itr, 1)
    f(item_1) && return get_if(item_1)
    item_2 = getfield(itr, 2)
    f(item_2) && return get_if(item_2)
    item_3 = getfield(itr, 3)
    f(item_3) && return get_if(item_3)
    return get_else()
end
@generated _unrolled_ifelse(::Val{N}, f, get_if, get_else, itr) where {N} =
    quote
        Base.@_propagate_inbounds_meta
        getitem = itr isa Tuple ? getfield : generic_getindex
        Base.Cartesian.@nexprs $N n -> begin
            item = getitem(itr, n)
            f(item) && return get_if(item)
        end
        return get_else()
    end

Base.@propagate_inbounds _unrolled_ifelse(
    ::Val{0},
    f,
    get_if,
    get_else,
    itr1,
    itr2,
) = get_else()
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{1},
    f,
    get_if,
    get_else,
    itr1,
    itr2,
)
    f(generic_getindex(itr1, 1)) && return get_if(generic_getindex(itr2, 1))
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{2},
    f,
    get_if,
    get_else,
    itr1,
    itr2,
)
    f(generic_getindex(itr1, 1)) && return get_if(generic_getindex(itr2, 1))
    f(generic_getindex(itr1, 2)) && return get_if(generic_getindex(itr2, 2))
    return get_else()
end
Base.@propagate_inbounds function _unrolled_ifelse(
    ::Val{3},
    f,
    get_if,
    get_else,
    itr1,
    itr2,
)
    f(generic_getindex(itr1, 1)) && return get_if(generic_getindex(itr2, 1))
    f(generic_getindex(itr1, 2)) && return get_if(generic_getindex(itr2, 2))
    f(generic_getindex(itr1, 3)) && return get_if(generic_getindex(itr2, 3))
    return get_else()
end
@generated _unrolled_ifelse(
    ::Val{N},
    f,
    get_if,
    get_else,
    itr1,
    itr2,
) where {N} = quote
    Base.@_propagate_inbounds_meta
    Base.Cartesian.@nexprs $N n -> begin
        f(generic_getindex(itr1, n)) && return get_if(generic_getindex(itr2, n))
    end
    return get_else()
end

@generated function _unrolled_allequal(::Val{N}, f, itr) where {N}
    N <= 1 && return true
    return quote
        Base.@_propagate_inbounds_meta
        getitem = itr isa Tuple ? getfield : generic_getindex
        f_first = f(getitem(itr, 1))
        return Base.Cartesian.@nall $(N - 1) n ->
            f(getitem(itr, n + 1)) === f_first
    end
end
