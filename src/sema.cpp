#include "sema.h"

#include "AST.h"
#include "AST_Visitor.h"
#include "gir.h"
#include "util/pointer_union.h"

#include <variant>

struct AddressOrValue {
    enum class Kind : u8 {
        Address,
        Value,
    };

    llvm::PointerIntPair<GIR::Value *NONNULL, 1, u8> value_;

    AddressOrValue(GIR::Value *value, Kind kind, TypeID type)
        : value_{value, u8(kind)} {}

    static AddressOrValue value(GIR::Value *value, TypeID type) {
        return AddressOrValue{value, Kind::Address, type};
    }

    static AddressOrValue address(GIR::Value *address, TypeID type) {
        return AddressOrValue{address, Kind::Address, type};
    }

    GIR::Value *get() const {
        return value_.getPointer();
    }

    Kind getKind() const {
        return Kind(value_.getInt());
    }
};

struct BuilderContext {
    GIR::Builder& builder;

    BuilderContext(GIR::Builder& builder) : builder{builder} {}

    GIR::Value *asValue(AddressOrValue addressOrValue, TypeID type) {
        switch (addressOrValue.getKind()) {
            case AddressOrValue::Kind::Address:
                return builder.createLoad(addressOrValue.get(), type);
            case AddressOrValue::Kind::Value:
                return addressOrValue.get();
        }
    }
};

// TODO: Either a base or a contained struct for 

struct TypeConstraint {
    u32 value;
};

struct ExpressionResult {
    // Intrusive tagged union.
    enum class Outcome : u8 {
        Error,
        Constraint,
        Typed,
    };
    struct Error {
        Outcome outcome = Outcome::Error;

        Error() {}
    };
    struct Constraint {
        Outcome outcome = Outcome::Constraint;
        TypeConstraint constraint;
        union {
            llvm::APInt *integer;
        } value;

        Constraint(TypeConstraint constraint) : constraint{constraint} {}
    };
    struct Typed {
        Outcome outcome = Outcome::Typed;
        TypeID type;
        GIR::Value *value;

        Typed(TypeID type, GIR::Value *value) : type{type}, value{value} {}
    };

    static_assert(std::is_trivially_copyable_v<Error>);
    static_assert(std::is_trivially_copyable_v<Constraint>);
    static_assert(std::is_trivially_copyable_v<Typed>);

    static_assert(offsetof(Error, outcome) == offsetof(Constraint, outcome) && offsetof(Constraint, outcome) == offsetof(Typed, outcome));

    union Result {
        Error error;
        Constraint constraint;
        Typed typed;
    };
    Result result;

    bool isError() const {
        return result.error.outcome == Outcome::Error;
    }

    bool isConstraint() const {
        return result.error.outcome == Outcome::Constraint;
    }

    bool isType() const {
        return result.error.outcome == Outcome::Typed;
    }

    static ExpressionResult error() {
        return {{.error=Error{}}};
    }

    static ExpressionResult constraint(TypeConstraint constraint) {
        return {{.constraint=Constraint{constraint}}};
    }

    static ExpressionResult type(TypeID type, GIR::Value *value) {
        return {{.typed=Typed{type, value}}};
    }
};

template <typename T>
class TypeVisitorMixin {
protected:
    template <typename Func>
    auto visitType(TypeID type, Func&& visitor) {



    }

    friend T;
};

static_assert(std::is_trivially_copyable_v<ExpressionResult>);
static_assert(sizeof(ExpressionResult) <= 16);

namespace {
    // What do we need to return from an expression?
    struct ExpressionChecker {
        ExpressionResult visit(AST::Identifier *identifier) {
            // TODO: Find in scope manager


        }

        ExpressionResult visit(AST::UnaryExpression *unary) {
            switch (unary->getOp()) {
                case AST::UnaryOperator::PrefixDereference:
                case AST::UnaryOperator::PostfixDereference: {
                    auto target = check(&unary->getTarget());





                    // TODO: Check for pointer type.
                    // TODO: asValue and wrap as address.
                }
                default:
                    return {};
            }
        }

        ExpressionResult visit(AST::MemberAccessExpression *memberAccess) {
            auto target = check(&memberAccess->getTarget());

            
        }

        ExpressionResult visit(AST::SubscriptExpression *subscript) {
            auto target = check(&subscript->getTarget());



        }

        ExpressionResult visit(AST::Self *self) {

        }

        ExpressionResult logicalAnd(AST::BinaryExpression *logicalAnd) {
            assert(logicalAnd->getOp() == AST::BinaryOperator::LogicalAnd);
        }

        ExpressionResult logicalor(AST::BinaryExpression *logicalOr) {
            assert(logicalOr->getOp() == AST::BinaryOperator::LogicalOr);

            auto left = check(&logicalOr->getLeft());

            // make a block for the right hand side and patch it in.
            
            auto right = check(&logicalOr->getLeft());
            

            // Make an end block and patch it in.
            

        }


        ExpressionResult visit(AST::BinaryExpression *binary) {

        }


        ExpressionResult visit(AST::IntegerLiteral *integer) {
            // TODO: Make temporary integer value.
            // TODO: Make constraint
        }

        ExpressionResult visit(AST::FloatingPointLiteral *floating) {
            // TODO: Make temporary FP value.
            // TODO: Make constraint

        }

        ExpressionResult visit(AST::StringLiteral *string) {


        }

        ExpressionResult visit(AST::BooleanLiteral *boolean) {
            // TODO: Use interned true and false values.
            if (boolean->getValue()) {
                return ExpressionResult::type(SpecialTypes::boolType, GIR::trueConstant);
            } else {
                return ExpressionResult::type(SpecialTypes::boolType, GIR::falseConstant);
            }
        }

        ExpressionResult visit(AST::NilLiteral *nil) {

        }

        ExpressionResult visit(AST::CharacterLiteral *nil) {

        }

        ExpressionResult visit(AST::IntrinsicExpression *intrinsic) {
            return {};
        }

        ExpressionResult visit(AST::InferredMemberAccessExpression *inferredMemberAccess) {
            return {};
        }

        ExpressionResult visit(AST::CallExpression *call) {
            return {};
        }

        ExpressionResult visit(AST::InitializerExpression *initializer) {
            return {};
        }

        ExpressionResult check(AST::Expression *expression) {
            return AST::visitExpression(expression, [&](auto *expression) {
                return visit(expression);
            });
        }

    };
}


struct AssignmentTargetResult {
    GIR::Value *address_;
    Optional<TypeID> type_;

    AssignmentTargetResult()
        : address_{nullptr}, type_{} {}
    AssignmentTargetResult(GIR::Value *address, TypeID type)
        : address_{address}, type_{type} {}

    bool error() const {
        return not type_;
    }

    bool ok() const {
        return type_;
    }

    TypeID type() const {
        assert(ok());
        return type_;
    }

    GIR::Value *NONNULL address() const {
        return address_;
    }
};

namespace {
    struct AssignmentTargetChecker {
        AST::AssignmentStatement *assignment;

        void error(AST::Expression *expression, std::string_view message) {

        }


        AssignmentTargetResult visit(AST::Identifier *identifier) {
            // TODO: Find in scope manager

        }

        AssignmentTargetResult visit(AST::UnaryExpression *unary) {
            switch (unary->getOp()) {
                case AST::UnaryOperator::PrefixDereference:
                case AST::UnaryOperator::PostfixDereference: {
                    // TODO: Check for pointer type.
                    // TODO: asValue and wrap as address.
                }
                default:
                    error(unary, "Cannot assign to result of unary operation.");
                    return {};
            }
        }

        AssignmentTargetResult visit(AST::MemberAccessExpression *memberAccess) {
            auto target = check(&memberAccess->getTarget());

            
        }

        AssignmentTargetResult visit(AST::SubscriptExpression *subscript) {

        }

        AssignmentTargetResult visit(AST::Self *self) {

        }

        AssignmentTargetResult visit(AST::BinaryExpression *binary) {
            error(binary, "Cannot assign to result of binary operation.");
            return {};
        }

        AssignmentTargetResult visit(AST::Literal *literal) {
            error(literal, "Cannot assign to literal value.");
            return {};
        }

        AssignmentTargetResult visit(AST::IntrinsicExpression *intrinsic) {
            error(intrinsic, "Cannot assign to intrinsic.");
            return {};
        }

        AssignmentTargetResult visit(AST::InferredMemberAccessExpression *inferredMemberAccess) {
            error(inferredMemberAccess, "Cannot assign to inferred member access.");
            return {};
        }

        AssignmentTargetResult visit(AST::CallExpression *call) {
            error(call, "Cannot assign to call result.");
            return {};
        }

        AssignmentTargetResult visit(AST::InitializerExpression *initializer) {
            error(initializer, "Cannot assign to initializer expression.");
            return {};
        }

        AssignmentTargetResult check(AST::Expression *expression) {
            return AST::visitExpression(expression, [&](auto *expression) {
                return visit(expression);
            });
        }
    };
}

namespace {
    struct FunctionChecker {
        using DeclarationResult = int;
        using StatementResult = int;

        using TypeConstraint = int;

        /// Check that an l-value is well-formed and can be assigned to.
        AssignmentTargetResult checkAssignmentTarget(AST::Expression *expression) {

        }

        /// Check that an r-value is semantically well-formed.
        ExpressionResult checkExpression(AST::Expression *expression, Optional<TypeID> type) {

        }

        // Declarations

        DeclarationResult visit(AST::FunctionDeclaration *function) {
            // Recursively check function.
        }

        DeclarationResult visit(AST::VariableDeclaration *variable) {

        }

        DeclarationResult visit(AST::StatementDeclaration *statement) {

        }

        // Statements

        StatementResult visit(AST::ForStatement *forStatement) {
            // TODO: Insert reset point for locals


            // TODO: Push loop info

        }

        StatementResult visit(AST::WhileStatement *whileStatement) {
            // TODO: Insert reset point for locals
            
            for (auto condition : whileStatement->getConditions()) {

            }


            // TODO: Push loop info





			

        }

        StatementResult visit(AST::IfStatement *ifStatement) {
            for (int i = 0; i < ifStatement->getBranchCount(); ++i) {
                auto& branch = ifStatement->getBranch(i);

                for (auto condition : branch.getConditions()) {
                    bool ok = util::visit(condition, overloaded {
                        [&](AST::ConditionalUnwrap *unwrap) -> bool {


                            return false;
                        },
                        [&](AST::Expression *value) -> bool {
							auto result = checkExpression(value, SpecialTypes::boolType);

                            return false;
                        },
                    });
                }
            }
        }

        StatementResult visit(AST::GuardStatement *guardStatement) {

        }

        StatementResult visit(AST::AssignmentStatement *assignmentStatement) {
            auto targetResult = checkAssignmentTarget(&assignmentStatement->getTarget());

            if (not targetResult.ok()) {
                return {};
            }
            TypeID assignmentType = targetResult.type();

            auto valueResult = checkExpression(&assignmentStatement->getValue(), assignmentType);







        }

        StatementResult visit(AST::ExpressionStatement *expression) {
            auto valueResult = checkExpression(&expression->getExpression(), {});


            // TODO: Check value.
            // TODO: Check if unused
        }
    };
}

namespace Sema {
    GIR::Function checkFunction(AST::FunctionDeclaration *function);
}

namespace {
}
