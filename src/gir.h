#pragma once

#include "common.h"

namespace GIR {
    class BasicBlock;
    class Function;

    class Align {
        u8 alignment;

        Align() : alignment{0} {}
        Align(u8 alignment) : alignment{u8(alignment + 1)} {}
    };

    class Interner;
}

#include "memory.h"

#include "gir_inc.h"

#include <vector>

namespace GIR {
    namespace detail {
        template <typename T>
        struct ValidatePointerVariantMember {
            static constexpr bool OK = false;
        };

        template <typename T>
        struct ValidatePointerVariantMember<T*> {
            using Type = std::remove_cv_t<T>;
            static_assert(std::derived_from<Type, GIR::Value>, "Node type must be derived from GIR::Value");
            static constexpr bool OK = true;
        };



    };

    template <typename... Nodes>
    struct PointerVariant {
        static_assert(sizeof...(Nodes) > 0, "Cannot make an empty PointerVariant");
        static_assert((detail::ValidatePointerVariantMember<Nodes>::OK && ...));
        // TODO: Check that no type derives from another.

    };
}

namespace GIR {
    struct Interner {
        static GIR::True true_;
        static GIR::True false_;
    };

    extern GIR::BooleanConstant *trueConstant;
    extern GIR::BooleanConstant *falseConstant;
}

namespace GIR {
    class BasicBlock {
        Instruction *entry;
        Instruction *terminator;

        void insertInstructionBefore(Instruction *instruction, Instruction *before) {
            assert(instruction != nullptr);

            instruction->prev = before->prev;
            instruction->next = before;
            if (before->prev) {
                before->prev->next = instruction;
            }
            before->prev = instruction;

            if (auto *terminator_ = llvm::dyn_cast<Branch>(instruction)) {
                assert(terminator == nullptr);
                terminator = terminator_;
            }
        }

        void insertInstructionAfter(Instruction *instruction, Instruction *after) {
            assert(instruction != nullptr);

            instruction->next = after->next;
            instruction->prev = after;
            if (after->next) {
                after->next->prev = instruction;
            }
            after->next = instruction;

            if (auto *terminator_ = llvm::dyn_cast<Branch>(instruction)) {
                assert(terminator == nullptr);
                terminator = terminator_;
            }
        }

        friend class Builder;
    };

    class Function {
        BumpAllocator allocator;
        std::vector<BasicBlock *> blocks;
        std::vector<Local *> locals;

        Function() {}

        friend class Builder;
    };

    class Builder {
        BumpAllocator& allocator;
        Function *function;
        BasicBlock *block = nullptr;
        Instruction *previous = nullptr;
    public:
        Builder(Function *function) : allocator{function->allocator}, function{function} {}

        static constexpr TypeID VOID = SpecialTypes::voidType;

        void writeInstruction(Instruction *instruction) {
            if (instruction == nullptr) {
                block->entry = instruction;
            } else {
                block->insertInstructionAfter(instruction, previous);
            }
            previous = instruction;
        }

        Local *addLocal(TypeID type) {
            Local *local = Local::create(allocator, type, 1);
            function->locals.push_back(local);
            return local;
        }

        BasicBlock * NONNULL createUnpatchedBlock() {
            void *space = allocator.allocate<BasicBlock>();
            auto *block = new(space) BasicBlock();
            return block;
        }

        ConditionalBranch * NONNULL createConditionalBranch(Value *condition, BasicBlock *ifTrue, BasicBlock *ifFalse) {
            ConditionalBranch *branch = ConditionalBranch::create(allocator, VOID, condition, ifTrue, ifFalse);
            writeInstruction(branch);
            return branch;
        }

        Jump * NONNULL createJump(BasicBlock *target) {
            Jump *jump = Jump::create(allocator, VOID, target);
            writeInstruction(jump);
            return jump;
        }

        Load * NONNULL createLoad(Value *address, TypeID type) {
            // Validate against pointee type.
            Load *load = Load::create(allocator, type, address);
            writeInstruction(load);
            return load;
        }

        And * NONNULL createAnd(Value *left, Value *right) {
            assert(left->getType() == right->getType());

            And *and_ = And::create(allocator, left->getType(), left, right);
            writeInstruction(and_);
            return and_;
        }

        Or * NONNULL createOr(Value *left, Value *right) {
            assert(left->getType() == right->getType());

            Or *or_ = Or::create(allocator, left->getType(), left, right);
            writeInstruction(or_);
            return or_;
        }

        Xor * NONNULL createXor(Value *left, Value *right) {
            assert(left->getType() == right->getType());

            Xor *xor_ = Xor::create(allocator, left->getType(), left, right);
            writeInstruction(xor_);
            return xor_;
        }

        Negate * NONNULL createNegate(Value *target) {
            Negate *negate = Negate::create(allocator, target->getType(), target);
            writeInstruction(negate);
            return negate;
        }
    };

}
