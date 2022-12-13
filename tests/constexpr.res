// from cpp reference: https://en.cppreference.com/w/cpp/language/if

auto get_value(T t)
{
    if constexpr (0)
        return *t; // deduces return type to int for T = int*
    else
        return t;  // deduces return type to int for T = int
}

auto get_value(T t)
{
    if (0)
        return *t; // deduces return type to int for T = int*
    else
        return t;  // deduces return type to int for T = int
}
