#pragma once

#include "AST.h"

#include "gir.h"

namespace Sema {
    GIR::Function checkFunction(AST::FunctionDeclaration *function);
}
