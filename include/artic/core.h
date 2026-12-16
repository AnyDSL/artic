#ifndef ARTIC_CORE_H
#define ARTIC_CORE_H

#include "artic/ast.h"
#include "artic/overloads.h"

namespace artic {
    struct CoreDeclarations {

#define OVERLOAD_TRAIT(op_tag, op_name, op_trait, op) \
        std::optional<ast::ModDecl*> op_trait;
        OVERLOADS(OVERLOAD_TRAIT)
#undef OVERLOAD_TRAIT

    };
}

#endif
