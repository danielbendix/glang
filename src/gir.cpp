#include "gir.h"

GIR::True GIR::Interner::true_{SpecialTypes::boolType};
GIR::True GIR::Interner::false_{SpecialTypes::boolType};

GIR::BooleanConstant *GIR::trueConstant = &Interner::true_;
GIR::BooleanConstant *GIR::falseConstant = &Interner::false_;
