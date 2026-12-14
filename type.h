#pragma once

#include <array>
#include <cstddef>
#include <type_traits>
#include <concepts>
#include <tuple>
#include <utility>

#if defined(JUST_UNIQUE_CXX23_USE_CLANG_BUILTIN)
#if !defined(__clang__)
#error "JUST_UNIQUE_CXX23_USE_CLANG_BUILTIN requires Clang"
#elif !defined(__has_builtin)
#error "JUST_UNIQUE_CXX23_USE_CLANG_BUILTIN requires __has_builtin"
#elif !__has_builtin(__builtin_dedup_pack)
#error "This Clang version does not support __builtin_dedup_pack"
#endif
#endif

#if defined(__cpp_pack_indexing) && __cplusplus > 202302L
#define JUST_PACK_INDEXING 1
#endif

#if defined(__cpp_impl_reflection) && \
    __cpp_impl_reflection >= 202506L && __has_include(<meta>)
#define JUST_REFLECTION 1
#endif

#if !defined(JUST_NO_BUILTIN_DEDUP) && defined(__has_builtin)
#if __has_builtin(__builtin_dedup_pack)
#define JUST_BUILTIN_DEDUP 1
#endif
#endif

#if defined(__has_builtin)
#if __has_builtin(__type_pack_element)
#define JUST_TYPE_PACK_ELEMENT 1
#endif
#endif

#if defined(JUST_REFLECTION)
#include <algorithm>
#include <bit>
#include <meta>
#include <vector>
#endif

namespace Just{

template<class ..._Ty>
struct _Type_list{};

template<class _Ty,class ..._Args>
inline constexpr bool _Contain =
    (__is_same(_Ty, _Args) || ...);

template<class ..._Ty>
struct _Concat;

template<>
struct _Concat<>{
    using _Type = _Type_list<>;
};

template<class _Ty>
struct _Concat<_Ty>{
    using _Type =_Ty;
};

template<class ..._Ty,class ..._U>
struct _Concat<_Type_list<_Ty...>,_Type_list<_U...>>{
using _Type =_Type_list<_Ty...,_U...> ;
};

template<class ..._Ty,class ..._Uy,class ..._Ts,class ..._Args>
struct _Concat<_Type_list<_Ty...>,_Type_list<_Uy...>,_Type_list<_Ts...>,_Args...>{
    using _Type = typename  _Concat<_Type_list<_Ty...,_Uy...,_Ts...>, _Args...>::_Type;
};

template<class ..._Ty>
using Concat_t=typename  _Concat<_Ty...>::_Type;

namespace detail {

#if !defined(JUST_REFLECTION) && !defined(JUST_BUILTIN_DEDUP)

template<class>
inline constexpr char type_key = 0;

template<std::size_t N>
struct _Unique_indices {
    std::array<std::size_t, N> indices{};
    std::size_t count = 0;
};

template<class... Ts>
consteval auto _First_occurrences() {
    constexpr std::size_t count = sizeof...(Ts);
    const std::array<const char*, count> keys{&type_key<Ts>...};
    _Unique_indices<count> result{};
    const char* const* key_data = keys.data();
    std::size_t* index_data = result.indices.data();

    for (std::size_t i = 0; i < count; ++i) {
        std::size_t j = 0;
        while (j < result.count &&
               key_data[index_data[j]] != key_data[i]) {
            ++j;
        }
        if (j == result.count) {
            index_data[result.count++] = i;
        }
    }
    return result;
}

template<class... Ts>
inline constexpr auto unique_indices = _First_occurrences<Ts...>();

template<std::size_t, class>
struct _Unique_slot {};

template<class Sequence, class... Ts>
struct _Unique_table;

template<std::size_t... Indices, class... Ts>
struct _Unique_table<std::index_sequence<Indices...>, Ts...>
    : _Unique_slot<Indices, Ts>... {};

template<std::size_t Index, class T>
std::type_identity<T> _Pick_unique_type(_Unique_slot<Index, T>*);

template<class Sequence, class... Ts>
struct _Unique_select;

template<std::size_t... Indices, class... Ts>
struct _Unique_select<std::index_sequence<Indices...>, Ts...> {
    using _Table = _Unique_table<std::index_sequence_for<Ts...>, Ts...>;
    using type = _Type_list<typename decltype(
        detail::_Pick_unique_type<
            unique_indices<Ts...>.indices[Indices]
        >(static_cast<_Table*>(nullptr)))::type...>;
};

#elif defined(JUST_REFLECTION)

consteval std::size_t _Hash_of(std::meta::info type) {
    std::size_t hash = 14695981039346656037ull;
    for (char character : std::meta::display_string_of(type)) {
        hash = (hash ^ static_cast<unsigned char>(character)) *
               1099511628211ull;
    }
    return hash;
}

template<class... Ts>
consteval std::meta::info _Unique_reflection() {
    std::vector<std::meta::info> types{^^Ts...};
    std::vector<std::meta::info> unique_types;
    std::vector<std::size_t> slots(
        std::bit_ceil(2 * sizeof...(Ts) + 1), 0);
    const std::size_t mask = slots.size() - 1;

    for (auto type : types) {
        std::size_t slot = _Hash_of(type) & mask;
        while (slots[slot] != 0 &&
               unique_types[slots[slot] - 1] != type) {
            slot = (slot + 1) & mask;
        }
        if (slots[slot] == 0) {
            unique_types.push_back(type);
            slots[slot] = unique_types.size();
        }
    }
    return std::meta::substitute(^^_Type_list, unique_types);
}

#endif

} // namespace detail

template<class _List>
struct _Unique;

template<class... Ts>
struct _Unique<_Type_list<Ts...>> {
#if defined(JUST_BUILTIN_DEDUP)
    using _Type = _Type_list<__builtin_dedup_pack<Ts...>...>;
#elif defined(JUST_REFLECTION)
    using _Type = typename [: detail::_Unique_reflection<Ts...>() :];
#else
    using _Type = typename detail::_Unique_select<
        std::make_index_sequence<detail::unique_indices<Ts...>.count>,
        Ts...>::type;
#endif
};

template<class _List>
using Unique_t = typename _Unique<_List>::_Type;

template<class _Container>
struct _Rename_one;

template<template<class...> class _Container, class... _Types>
struct _Rename_one<_Container<_Types...>> {
    using _Type = _Type_list<_Types...>;
};

template<class... _Containers>
struct _Rename {
    using _Type = Unique_t<
        Concat_t<typename _Rename_one<_Containers>::_Type...>>;
};

template<class _Container>
struct _Rename<_Container> : _Rename_one<_Container> {};
template<class ..._Ty>
using Rename=typename _Rename<_Ty...>::_Type;

template<class ..._Ty>
using Rename_t=typename _Rename<_Ty...>::_Type;

template<template<class ...> class _Inter,class ..._Ty>
struct _Transform;

template<template<class ...>class _Inter, template<class...>class _Ty ,class ..._Args>
struct _Transform<_Inter,_Ty<_Args...>>{
using _Apply =_Inter<_Args...>;
};

template<template<class ...> class _Inter,class ..._Ty>
using Transform_a= typename  _Transform<_Inter,_Ty...>::_Apply;

template<template<class ...> class _Inter,class ..._Ty>
using Transform_t= typename  _Transform<_Inter,_Ty...>::_Apply;

template<std::size_t N, class ..._Ty>
struct _Type_list_get;

#if defined(JUST_PACK_INDEXING)
template<std::size_t N, class... _Types>
struct _Type_list_get<N, _Type_list<_Types...>> {
    static_assert(N < sizeof...(_Types), "Index out of bounds");
    using _value = _Types...[N];
};
#elif defined(JUST_TYPE_PACK_ELEMENT)
template<std::size_t N, class... _Types>
struct _Type_list_get<N, _Type_list<_Types...>> {
    static_assert(N < sizeof...(_Types), "Index out of bounds");
    using _value = __type_pack_element<N, _Types...>;
};
#else
template<class _Ty,class ..._Args>
struct _Type_list_get<0, _Type_list<_Ty, _Args...>> {
    using _value = _Ty;
    using _Next = _Type_list_get<0, _Type_list<_Args...>>;
};
template<std::size_t N, class _Ty,class ..._Args>
struct _Type_list_get<N, _Type_list<_Ty, _Args...>> {
    static_assert(N < sizeof...(_Args)+1, "Index out of bounds");
      using _value=typename _Type_list_get<N - 1, _Type_list<_Args...>>::_value;
    using _Next =  _Type_list_get<N + 1, _Type_list<_Args...>>;
  
};
#endif

template<std::size_t N, class ..._Ty>
using Type_list_get_t=typename _Type_list_get<N,_Ty...>::_value;


template<std::size_t N,class ..._Ty>
struct _Type_list_index;

template<std::size_t N,class ..._Ty>
struct _Type_list_index<N,std::tuple<_Ty...>>{
#if defined(JUST_PACK_INDEXING)
    static_assert(N < sizeof...(_Ty), "Index out of bounds");
    using _value = _Ty...[N];
#elif defined(JUST_TYPE_PACK_ELEMENT)
    static_assert(N < sizeof...(_Ty), "Index out of bounds");
    using _value = __type_pack_element<N, _Ty...>;
#else
    using _value=Type_list_get_t<N,_Type_list<_Ty...>>;
#endif
};

template<std::size_t N, class _Tuple>
using Type_list_index_t=typename _Type_list_index<N,_Tuple>::_value;
template<class _Tuple>
struct _is_tuple : std::false_type {};


template<class ..._Args>
struct _is_tuple<std::tuple<_Args...>> : std::true_type {};

template<class ..._Args>
concept is_tuple = _is_tuple<std::remove_cvref_t<_Args>...>::value;

namespace detail {

template<std::size_t... _Sizes>
inline constexpr auto _Cat_map = [] {
    std::array<std::pair<std::size_t, std::size_t>,
               (std::size_t{0} + ... + _Sizes)> map{};
    const std::array<std::size_t, sizeof...(_Sizes)> sizes{_Sizes...};
    for (std::size_t outer = 0, index = 0;
         outer < sizes.size(); ++outer) {
        for (std::size_t inner = 0; inner < sizes[outer]; ++inner) {
            map[index++] = {outer, inner};
        }
    }
    return map;
}();

template<class _Ret, std::size_t... _Indices, class... _Tuples>
constexpr _Ret _Cat_call(std::index_sequence<_Indices...>,
                         _Tuples&&... _tuples) {
    [[maybe_unused]] constexpr auto& map =
        _Cat_map<std::tuple_size_v<std::remove_cvref_t<_Tuples>>...>;
    auto tuple_bundle = std::forward_as_tuple(
        std::forward<_Tuples>(_tuples)...);
    return _Ret{
        std::get<map[_Indices].second>(
            std::get<map[_Indices].first>(std::move(tuple_bundle)))...
    };
}

} // namespace detail

inline constexpr struct Tuple_cat_fn {
    template<class... Ts>
    requires (is_tuple<std::remove_cvref_t<Ts>> && ...)
    constexpr auto operator()(Ts&&... ts) const
        noexcept(noexcept(std::tuple_cat(std::forward<Ts>(ts)...)))
        -> decltype(std::tuple_cat(std::declval<Ts>()...))
    {
        using _Ret = decltype(std::tuple_cat(std::declval<Ts>()...));
        constexpr std::size_t total =
            (std::size_t{0} + ... +
             std::tuple_size_v<std::remove_cvref_t<Ts>>);
        if constexpr (sizeof...(Ts) == 1) {
            return (std::forward<Ts>(ts), ...);
        } else {
            return detail::_Cat_call<_Ret>(
                std::make_index_sequence<total>{},
                std::forward<Ts>(ts)...);
        }
    }
} Tuple_cat{};

template<class _List>
struct Size{
};

template<class ..._T>
struct Size<_Type_list<_T...>>{
inline static  constexpr auto size=sizeof...(_T);
};

template<class _List>
inline constexpr std::size_t Size_v=Size<_List>::size;

template<class _List>
using Size_t=std::integral_constant<std::size_t, Size_v<_List>>;

template<class _List>
struct Empty;


template<class ..._T>
struct Empty<_Type_list<_T...>>{
inline static constexpr auto empty=sizeof...(_T)==0;
};
template<class _List>
inline constexpr bool Empty_v=Empty<_List>::empty;
template<class _List>
using Empty_t=std::integral_constant<bool, Empty_v<_List>>;

template<class _List>
struct Front;

template<class _T, class ..._Y>
struct Front<_Type_list<_T,_Y...>>{
    using type=_T;
};
template<class _List>
using Front_t=typename Front<_List>::type;

template<class _List>
struct PopFront;

template<class _T, class ..._Y>
struct PopFront<_Type_list<_T,_Y...>>{
    using type=_Type_list<_Y...>;
};
template<class _List>
using PopFront_t=typename PopFront<_List>::type;
template<class _List, class _T>
struct PushFront;

template<class _T, class ..._Ty>
struct PushFront<_Type_list<_Ty...>,_T>{
    using type=_Type_list<_T,_Ty...>;
};
template<class _List, class _T>
using PushFront_t=typename PushFront<_List,_T>::type;
template<class _List, class _T>
struct PushBack;

template<class _T, class ..._Ty>
struct PushBack<_Type_list<_Ty...>,_T>{
using type=_Type_list<_Ty...,_T>;
};
template<class _List, class _T>
using PushBack_t=typename PushBack<_List,_T>::type;

template<class _List, std::size_t _N>
struct At;

template<class... _T, std::size_t _N>
struct At<_Type_list<_T...>,_N>{
    static_assert(_N<sizeof...(_T), "Index out of bounds");
#if defined(JUST_PACK_INDEXING)
    using type = _T...[_N];
#elif defined(JUST_TYPE_PACK_ELEMENT)
    using type = __type_pack_element<_N, _T...>;
#else
    using type=Type_list_get_t<_N, _Type_list<_T...>>;
#endif
};
template<class _List, std::size_t _N>
using At_t=typename At<_List,_N>::type;

#if defined(JUST_PACK_INDEXING) || defined(JUST_TYPE_PACK_ELEMENT)
namespace detail {

template<bool... _Keep>
inline constexpr auto _Kept_indices = [] {
    constexpr std::size_t kept_count =
        (std::size_t{0} + ... + static_cast<std::size_t>(_Keep));
    std::array<std::size_t, kept_count> indices{};
    const std::array<bool, sizeof...(_Keep)> keep{_Keep...};
    for (std::size_t source = 0, target = 0;
         source < keep.size(); ++source) {
        if (keep[source]) {
            indices[target++] = source;
        }
    }
    return indices;
}();

template<class _List, bool... _Keep>
struct _Select_if;

template<>
struct _Select_if<_Type_list<>> {
    using type = _Type_list<>;
};

template<class... _Types, bool... _Keep>
struct _Select_if<_Type_list<_Types...>, _Keep...> {
    template<std::size_t... _Indices>
#if defined(JUST_PACK_INDEXING)
    static auto _Make(std::index_sequence<_Indices...>)
        -> _Type_list<
            _Types...[_Kept_indices<_Keep...>[_Indices]]...>;
#elif defined(JUST_TYPE_PACK_ELEMENT)
    static auto _Make(std::index_sequence<_Indices...>)
        -> _Type_list<__type_pack_element<
            _Kept_indices<_Keep...>[_Indices], _Types...>...>;
#endif

    using type = decltype(_Make(std::make_index_sequence<
        _Kept_indices<_Keep...>.size()>{}));
};

} // namespace detail
#endif

template<class _List, template<class> class _Pred>
struct Filter;


template<class ..._List, template<class> class _Pred>
struct Filter<_Type_list<_List...>,_Pred>{
#if defined(JUST_PACK_INDEXING) || defined(JUST_TYPE_PACK_ELEMENT)
using type=typename detail::_Select_if<_Type_list<_List...>,
    static_cast<bool>(_Pred<_List>::value)...>::type;
#else
using type= Concat_t<std::conditional_t<_Pred<_List>::value, _Type_list<_List>,_Type_list<>>...>;
#endif
};
template<class _List, template<class> class _Pred>
using Filter_t=typename Filter<_List,_Pred>::type;

template<class List, template<class> class _Pred>
struct RemoveIf;

template<class ..._List, template<class> class _Pred>
struct RemoveIf<_Type_list<_List...>,_Pred>{
#if defined(JUST_PACK_INDEXING) || defined(JUST_TYPE_PACK_ELEMENT)
using type=typename detail::_Select_if<_Type_list<_List...>,
    !static_cast<bool>(_Pred<_List>::value)...>::type;
#else
using type= Concat_t<std::conditional_t< _Pred<_List>::value, _Type_list<>,_Type_list<_List>>...>;
#endif
};
template<class _List, template<class> class _Pred>
using RemoveIf_t=typename RemoveIf<_List,_Pred>::type;

template<class _List, template<class> class _Pred>
struct CountIf;

template<class ..._List, template<class> class _Pred>
struct CountIf<_Type_list<_List...>,_Pred>{
static constexpr auto size= (std::size_t{0}+...+static_cast<std::size_t>(_Pred<_List>::value));
};
template<class _List, template<class> class _Pred>
inline constexpr std::size_t CountIf_v=CountIf<_List,_Pred>::size;
template<class _List, template<class> class _Pred>
using CountIf_t=std::integral_constant<std::size_t, CountIf_v<_List,_Pred>>;

namespace detail {

template<template<class, class> class _Operation, class _State>
struct _Fold_state {
    using type = _State;

    template<class _T>
    auto operator+(std::type_identity<_T>) const
        -> _Fold_state<_Operation,
            typename _Operation<_State, _T>::type>;

    template<class _T>
    friend auto operator*(std::type_identity<_T>, _Fold_state)
        -> _Fold_state<_Operation,
            typename _Operation<_T, _State>::type>;
};

} // namespace detail

template<class List, class _Init,
         template<class, class> class _Operation>
struct FoldLeft;

template<class... _Types, class _Init,
         template<class, class> class _Operation>
struct FoldLeft<_Type_list<_Types...>,_Init,_Operation>{
    using type = typename decltype(
        (detail::_Fold_state<_Operation, _Init>{} + ... +
         std::type_identity<_Types>{}))::type;
};
template<class _List, class _Init,
         template<class, class> class _Operation>
using FoldLeft_t=typename FoldLeft<_List,_Init,_Operation>::type;

template<class List, class _Init,
         template<class, class> class _Operation>
struct FoldRight;

template<class... _Types, class _Init,
         template<class, class> class _Operation>
struct FoldRight<_Type_list<_Types...>,_Init,_Operation>{
    using type = typename decltype(
        (std::type_identity<_Types>{} * ... *
         detail::_Fold_state<_Operation, _Init>{}))::type;
};
template<class _List, class _Init,
         template<class, class> class _Operation>
using FoldRight_t=typename FoldRight<_List,_Init,_Operation>::type;

template<class List>
struct Reverse;

template<class... _Types>
struct Reverse<_Type_list<_Types...>> {
    template<std::size_t... _Indices>
    static auto _Make(std::index_sequence<_Indices...>) {
#if defined(JUST_PACK_INDEXING)
        return _Type_list<_Types...[sizeof...(_Types) - 1 - _Indices]...>{};
#elif defined(JUST_TYPE_PACK_ELEMENT)
        return _Type_list<__type_pack_element<
            sizeof...(_Types) - 1 - _Indices, _Types...>...>{};
#else
        return _Type_list<std::tuple_element_t<
            sizeof...(_Types) - 1 - _Indices,
            std::tuple<_Types...>>...>{};
#endif
    }

    using type = decltype(_Make(std::index_sequence_for<_Types...>{}));
};
template<class _List>
using Reverse_t=typename Reverse<_List>::type;

template<class _True, class _False>
struct _Partition_result
{
    using _True_type = _True;
    using _False_type = _False;
};

template<class List, template<class> class Pred>
struct Partition;

template<class... _Types, template<class> class _Pred>
struct Partition<_Type_list<_Types...>,_Pred>{
    using type = _Partition_result<
        Filter_t<_Type_list<_Types...>,_Pred>,
        RemoveIf_t<_Type_list<_Types...>,_Pred>>;
};
template<class _List, template<class> class _Pred>
using Partition_t=typename Partition<_List,_Pred>::type;

template<class List1, class List2>
struct Zip;

template<class... _As, class... _Bs>
struct Zip<_Type_list<_As...>,_Type_list<_Bs...>>{
    static_assert(sizeof...(_As) == sizeof...(_Bs),
                  "Zip requires lists of equal length");
    using type = _Type_list<std::pair<_As,_Bs>...>;
};

template<class _List1, class _List2>
using Zip_t=typename Zip<_List1,_List2>::type;

namespace detail {

#if defined(JUST_REFLECTION)

template<template<class, class> class _Compare>
struct _Comparator {
    template<class _A, class _B>
    static constexpr bool _Less = _Compare<_A, _B>::value;
};

template<class _Cmp, class _A, class _B>
inline constexpr bool _Less_v = _Cmp::template _Less<_A, _B>;

template<template<class, class> class _Compare, class... _Types>
consteval std::meta::info _Sorted() {
    std::vector<std::meta::info> source{^^_Types...};
    std::vector<std::meta::info> destination = source;

    const auto less = [](std::meta::info left, std::meta::info right) {
        return std::meta::extract<bool>(std::meta::substitute(
            ^^_Less_v, {^^_Comparator<_Compare>, left, right}));
    };

    const std::size_t count = source.size();
    for (std::size_t width = 1; width < count; width *= 2) {
        for (std::size_t first = 0; first < count;
             first += 2 * width) {
            const std::size_t middle = std::min(first + width, count);
            const std::size_t last = std::min(first + 2 * width, count);
            std::size_t left = first;
            std::size_t right = middle;
            std::size_t output = first;

            while (left < middle && right < last) {
                destination[output++] =
                    less(source[right], source[left])
                        ? source[right++] : source[left++];
            }
            while (left < middle) {
                destination[output++] = source[left++];
            }
            while (right < last) {
                destination[output++] = source[right++];
            }
        }
        source.swap(destination);
    }
    return std::meta::substitute(^^_Type_list, source);
}

#else

template<std::size_t, class>
struct _Sort_slot {};

template<class _Sequence, class... _Types>
struct _Sort_slots;

template<std::size_t... _Indices, class... _Types>
struct _Sort_slots<std::index_sequence<_Indices...>, _Types...>
    : _Sort_slot<_Indices, _Types>... {};

template<std::size_t _Index, class _Type>
std::type_identity<_Type> _Sort_at(_Sort_slot<_Index, _Type>*);

template<class _List>
struct _Sort_table;

template<class... _Types>
struct _Sort_table<_Type_list<_Types...>>
    : _Sort_slots<std::index_sequence_for<_Types...>, _Types...> {
    static constexpr std::size_t size = sizeof...(_Types);
};

template<class _List, std::size_t _Index>
using _Sort_elem = typename decltype(_Sort_at<_Index>(
    static_cast<_Sort_table<_List>*>(nullptr)))::type;

template<template<class, class> class _Compare,
         class _Left, class _Right, std::size_t _Index>
struct _Merge_step {
    static constexpr std::size_t left_index = [] {
        if constexpr (_Index == 0) {
            return std::size_t{0};
        } else {
            return _Merge_step<
                _Compare, _Left, _Right, _Index - 1>::next_left_index;
        }
    }();
    static constexpr std::size_t right_index = _Index - left_index;
    static constexpr bool take_right = [] {
        if constexpr (left_index == _Sort_table<_Left>::size) {
            return true;
        } else if constexpr (right_index == _Sort_table<_Right>::size) {
            return false;
        } else {
            return bool(_Compare<
                _Sort_elem<_Right, right_index>,
                _Sort_elem<_Left, left_index>>::value);
        }
    }();
    static constexpr std::size_t next_left_index =
        left_index + !take_right;
    using type = _Sort_elem<
        std::conditional_t<take_right, _Right, _Left>,
        take_right ? right_index : left_index>;
};

template<template<class, class> class _Compare,
         class _Left, class _Right, class _Sequence>
struct _Merge;

template<template<class, class> class _Compare,
         class _Left, class _Right, std::size_t... _Indices>
struct _Merge<_Compare, _Left, _Right,
              std::index_sequence<_Indices...>> {
    using type = _Type_list<
        typename _Merge_step<
            _Compare, _Left, _Right, _Indices>::type...>;
};

template<class _List, std::size_t _Offset, class _Sequence>
struct _Slice;

template<class _List, std::size_t _Offset, std::size_t... _Indices>
struct _Slice<_List, _Offset, std::index_sequence<_Indices...>> {
    using type = _Type_list<
        _Sort_elem<_List, _Offset + _Indices>...>;
};

template<template<class, class> class _Compare, class _List>
struct _Merge_sort {
    using type = _List;
};

template<template<class, class> class _Compare, class... _Types>
    requires (sizeof...(_Types) > 1)
struct _Merge_sort<_Compare, _Type_list<_Types...>> {
private:
    using _List = _Type_list<_Types...>;
    static constexpr std::size_t _Half = sizeof...(_Types) / 2;
    using _Left = typename _Merge_sort<_Compare, typename _Slice<
        _List, 0, std::make_index_sequence<_Half>>::type>::type;
    using _Right = typename _Merge_sort<_Compare, typename _Slice<
        _List, _Half,
        std::make_index_sequence<sizeof...(_Types) - _Half>>::type>::type;

public:
    using type = typename _Merge<
        _Compare, _Left, _Right,
        std::make_index_sequence<sizeof...(_Types)>>::type;
};

#endif

} // namespace detail

template<class List, template<class, class> class Compare>
struct Sort;

template<class... _Types, template<class, class> class _Compare>
struct Sort<_Type_list<_Types...>,_Compare>{
#if defined(JUST_REFLECTION)
    using type = typename [: detail::_Sorted<_Compare, _Types...>() :];
#else
    using type = typename detail::_Merge_sort<
        _Compare, _Type_list<_Types...>>::type;
#endif
};

template<class _List, template<class, class> class _Compare>
using Sort_t=typename Sort<_List,_Compare>::type;

}

