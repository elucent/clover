#include "jasmine/type.h"
#include "jasmine/ir.h"
#include "jasmine/mod.h"

namespace jasmine {
    TypeContext& typeContext(Module* module) {
        return module->typeContext();
    }

    TypeContext& typeContext(Function& fn) {
        return fn.typeContext();
    }
}