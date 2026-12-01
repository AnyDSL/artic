#ifndef ARTIC_BIND_H
#define ARTIC_BIND_H

#include <unordered_map>
#include <string_view>
#include <vector>
#include <algorithm>

#include "artic/symbol.h"
#include "artic/ast.h"
#include "artic/core.h"
#include "artic/log.h"

namespace artic {

/// Binds identifiers to the nodes of the AST.
class NameBinder : public Logger {
public:
    NameBinder(Log& log, Arena& arena, CoreDeclarations& core_declarations)
        : Logger(log)
        , cur_fn(nullptr)
        , cur_loop(nullptr)
        , cur_mod(nullptr)
        , arena_(arena)
        , core_declarations(core_declarations)
    {
        push_scope(true);
    }

    ~NameBinder() { pop_scope(); }

    /// Performs name binding on a whole program.
    /// Returns true on success, otherwise false.
    bool run(ast::ModDecl&);

    bool warn_on_shadowing = false;

    ast::FnExpr*   cur_fn;
    ast::LoopExpr* cur_loop;
    ast::ModDecl*  cur_mod;
    Arena& arena_;
    CoreDeclarations& core_declarations;

    void bind_head(ast::Decl&);
    void bind(ast::Node&);

    void push_scope(bool top_level = false) { scopes_.emplace_back(std::make_shared<SymbolTable>(top_level ? nullptr : scopes_.back())); }
    void pop_scope();

    std::shared_ptr<SymbolTable> current_scope() { return scopes_.back(); }

    void insert_symbol(ast::NamedDecl&, const std::string&);
    void insert_symbol(ast::NamedDecl& decl) {
        insert_symbol(decl, decl.id.name);
    }

    void remove_symbol(const std::string& name) {
        for (auto it = scopes_.rbegin(); it != scopes_.rend(); it++) {
            if (auto symbol = (*it)->find(name)) {
                (*it)->erase(name);
                return;
            }
        }
    }

    Symbol* find_symbol(const std::string& name) {
        for (auto it = scopes_.rbegin(); it != scopes_.rend(); it++) {
            if (auto symbol = (*it)->find(name)) {
                symbol->use_count++;
                return symbol;
            }
        }
        return nullptr;
    }

    Symbol* find_similar_symbol(const std::string& name) {
        Symbol* best = nullptr;
        auto min = levenshtein_threshold();
        for (auto it = scopes_.rbegin(); it != scopes_.rend(); it++)
            best = (*it)->find_similar(name, min, levenshtein);
        return best;
    }

    void unknown_member(const Loc&, const ast::NamedDecl*, const std::string_view&);

private:
    // Levenshtein distance is used to suggest similar identifiers to the user
    static constexpr size_t levenshtein_threshold() { return 3; }
    static size_t levenshtein(const std::string_view& a, const std::string_view& b, size_t max) {
        if (max == 0 || a.empty() || b.empty())
            return std::max(a.size(), b.size());
        auto d = a.front() != b.front() ? 1 : 0;
        auto d1 = levenshtein(a.substr(1), b, max - 1) + 1;
        auto d2 = levenshtein(a, b.substr(1), max - 1) + 1;
        auto d3 = levenshtein(a.substr(1), b.substr(1), max - d) + d;
        return std::min(d1, std::min(d2, d3));
    }

    std::vector<std::shared_ptr<SymbolTable>> scopes_;

    friend struct ast::ModDecl;
    friend struct ast::Path;
};

} // namespace artic

#endif // ARTIC_BIND_H
