#ifndef ARTIC_COMPILE_H
#define ARTIC_COMPILE_H

#include <filesystem>

#include "artic/log.h"
#include "artic/ast.h"
#include "artic/tir/tir.h"

#include "thorin/world.h"

namespace artic {

std::optional<std::filesystem::path> find_core_library_location();

/// Helper function to compile a set of files and generate an AST and a thorin module.
/// Errors are reported in the log, and this function returns true on success.
std::tuple<Ptr<ast::ModDecl>, std::unique_ptr<tir::Root>, bool> compile(
    const std::vector<std::string>& file_names,
    std::optional<std::filesystem::path> core_library_path,
    size_t tab_width,
    bool warns_as_errors,
    bool enable_all_warns,
    bool print_unspecialized,
    Arena&,
    thorin::World& world,
    Log& log);

}

#endif
