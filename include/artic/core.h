#ifndef ARTIC_CORE_H
#define ARTIC_CORE_H

#include "artic/ast.h"

namespace artic {
    struct CoreDeclarations {
        std::optional<ast::ModDecl*> mul_trait;
    };
}

#endif
