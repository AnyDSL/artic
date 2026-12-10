#ifndef ARTIC_COMPILE_H
#define ARTIC_COMPILE_H

#include "artic/log.h"
#include "artic/ast.h"

#include "thorin/world.h"

namespace artic {

/// Helper function to compile a set of files and generate an AST and a thorin module.
/// Errors are reported in the log, and this function returns true on success.
std::tuple<Ptr<ast::ModDecl>, bool> compile(
    const std::vector<std::string>& file_names,
    size_t tab_width,
    bool warns_as_errors,
    bool enable_all_warns,
    Arena&,
    thorin::World& world,
    Log& log);

}

#endif
