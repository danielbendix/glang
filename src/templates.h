#ifndef LANG_templates_h
#define LANG_templates_h

#include <concepts>
#include <functional>

template <typename... Types>
struct TypeList {};

template <class>
inline constexpr bool always_false_v = false;

template <typename T>
concept Pointer = std::is_pointer_v<T>;

template <typename... Fs>
struct overloaded : Fs... {
    
    overloaded(Fs&&... fs) : Fs{std::forward<Fs>(fs)}... {}

    using Fs::operator()...;
};

#endif // LANG_templates_h
