#ifndef ARTIC_TIR_SCOPE_H
#define ARTIC_TIR_SCOPE_H

#include "artic/tir/tir.h"

namespace artic::tir {

struct Mod;
struct Ctor;
struct SigVar;
struct Sig;
struct ExprBuilder;
struct LetRecBuilder;
struct Function;

struct Scope {
    Scope* parent;

    Scope(Scope* parent, std::string name) : parent(parent), name(name) {}
    Scope(const Scope&) = delete;

    bool is_child_of(const Scope*) const;
    const Scope& root() const;

    const Scope* find_scope(const Var*) const;
    bool is_in_scope(const Var*) const;

    /// resolves one step of let-binding
    const Node* lookup_var_single(const Var*) const;
private:
    Scope& new_child(std::string);
    void insert(const Var*, const Node*);

    std::string name;
    std::vector<std::unique_ptr<Scope>> child_scopes;
    std::unordered_map<const Var*, const Node*> vars;
    std::unordered_map<const Def*, const Var*> bound_defs;

    void dump() const;
    int depth() const;

    friend Module;
    friend Function;
    //friend TypeChecker;
    friend ExprBuilder;
    friend LetRecBuilder;
    friend AbstractBuilder;
    friend Builder;
    friend Ctor;
};

const Scope* unify_scopes(const Scope*, const Scope*);

/// Resolves N steps of let bindings, returns the last one entered (if any) and its corresponding def
std::tuple<const Var*, const Def*> lookup_var(const Scope& scope, const Var* var);

const Def* resolve_var(const Scope& scope, const Var* var);

template <typename T = Def>
const T* match_var(const Scope& scope, const Var* var) {
    auto [_, def] = lookup_var(scope, var);
    if (def)
        return def->isa<T>();
    return nullptr;
}

template <typename T = CtorDef>
const T* match_ctor_var(const Scope& scope, const CtorVar* var) {
    auto [_, def] = lookup_var(scope, var);
    if (def)
        return def->isa<T>();
    return nullptr;
}

}

#endif
