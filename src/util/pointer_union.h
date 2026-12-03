#pragma once

#include "templates.h"

#include "llvm/ADT/PointerUnion.h"

#include <utility>
#include <functional>
#include <concepts>
#include <cassert>

namespace visit_pointer_union::detail {
    template <typename Func, typename RV, typename... Pointers>
    RV visit_helper(llvm::PointerUnion<Pointers...> pointerUnion, Func&& visitor, TypeList<>) {
        llvm_unreachable("Somehow fell off end of pointer union visitor.");
    }

    template <typename Func, typename RV, typename Head, typename... Tail, typename... Pointers>
    RV visit_helper(llvm::PointerUnion<Pointers...> pointerUnion, Func&& visitor, TypeList<Head, Tail...>) {
        if (auto *head = llvm::dyn_cast<Head>(pointerUnion)) {
            return std::invoke(visitor, head);
        } else {
            return visit_helper(pointerUnion, std::forward<Func>(visitor), TypeList<Tail...>{});
        }
    }
}

namespace util {
    template <typename Func, typename... Pointers, typename RV = std::common_type_t<std::invoke_result_t<Func, Pointers>...>>
    RV visit(llvm::PointerUnion<Pointers...> pointerUnion, Func&& visitor) {
        static_assert(sizeof...(Pointers) > 0, "Cannot visit an empty pointer union.");
        static_assert((std::is_invocable_v<Func, Pointers> && ...), "Visitor must be able to visit all types in pointer union.");

        assert(pointerUnion.getOpaqueValue() != nullptr);

        if constexpr (std::is_void_v<RV>) {
            visit_pointer_union::detail::visit_helper<Func, RV>(pointerUnion, std::forward<Func>(visitor), TypeList<Pointers...>{});
        } else {
            RV result = visit_pointer_union::detail::visit_helper<Func, RV>(pointerUnion, std::forward<Func>(visitor), TypeList<Pointers...>{});
            return result;
        }
    }

}
