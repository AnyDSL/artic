#ifndef ARTIC_TIR_INSPECT_H
#define ARTIC_TIR_INSPECT_H

#include "artic/tir/tir.h"
#include "artic/tir/constructor.h"
#include "artic/tir/signature.h"
#include "artic/tir/module.h"
#include "artic/tir/type.h"
#include "artic/tir/value.h"
#include "artic/tir/scope.h"

namespace artic::tir {

// ---------------------------------------------------------------------------------------------------------------------
// Generic
// ---------------------------------------------------------------------------------------------------------------------

std::tuple<const Var*, const Def*> lookup_var(const Scope& scope, const Var* var);

const Def* resolve_var(const Scope& scope, const Var* var);

template <typename T = Def>
const T* match_var(const Scope& scope, const Var* var) {
    auto [_, def] = lookup_var(scope, var);
    if (def) {
        return def->isa<T>();
    }
    return nullptr;
}

std::tuple<const SigVar*, const Scope&> enter_sig_expr_generic(const Scope&, SigExpr);

// ---------------------------------------------------------------------------------------------------------------------
// Constructors
// ---------------------------------------------------------------------------------------------------------------------

std::tuple<const CtorVar*, const CtorDef*> lookup_ctor_var(const Scope& scope, const CtorVar* var);

template <typename T = CtorDef>
const T* match_ctor_var(const Scope& scope, const CtorVar* var) {
    auto [_, def] = lookup_ctor_var(scope, var);
    if (def) {
        return def->isa<T>();
    }
    return nullptr;
}

std::tuple<std::vector<const Constructor*>, const Node*, const Scope&> match_ctor_chain_generic(const Scope&, const CtorVar*);

template<typename T>
std::tuple<std::vector<const Constructor*>, const T*, const Scope&> match_ctor_chain(const Scope& scope, const CtorVar* var) {
    auto [chain, node, node_s] = match_ctor_chain_generic(scope, var);
    if (auto t = artic::isa<const T*>(node)) {
        return { chain, t, node_s };
    }
    return { chain, nullptr, node_s };
}

// ---------------------------------------------------------------------------------------------------------------------
// Signatures
// ---------------------------------------------------------------------------------------------------------------------

const Sig* lookup_sig_var_single(const Scope&, const SigVar*);
const SigDef* lookup_sig_var(const Scope&, const SigVar*);

const SigDef* resolve_sig_var(const Scope&, const SigVar*);

template <typename T = SigDef>
const T* match_sig_var(const Scope& scope, const SigVar* var) {
    auto def = lookup_sig_var(scope, var);
    if (def) {
        if (auto t = def->isa<T>())
            return t;
        if (auto sig_app = def->isa<SigApp>(); sig_app && sig_app->applied())
            return match_sig_var<T>(scope, sig_app->applied());
    }
    return nullptr;
}

std::tuple<const SigVar*, const Scope&> lookup_module_member(const Scope&, const SigVar*, const Key*);

/*template <typename T = SigDef>
std::tuple<const T*, const Scope&> match_sig_var_enter_incomplete(const Scope& scope, const SigVar* var) {
    auto def = lookup_sig_var(scope, var);
    if (def) {
        if (auto t = def->isa<T>())
            return { t, scope };
        if (auto incomplete = def->isa<IncompleteSignature>()) {
            if (auto ctor = match_ctor_var<SignatureConstructor>(scope, incomplete->ctor)) {
                auto [body_var, body_scope] = ctor->peek_body();
                return match_sig_var_enter_incomplete<T>(body_scope, body_var->as<SigVar>());
            }
        }
    }
    return { nullptr, scope };
}*/

// ---------------------------------------------------------------------------------------------------------------------
// Modules
// ---------------------------------------------------------------------------------------------------------------------

const ModDef* lookup_mod_var(const Scope& scope, const ModVar* var);

const ModDef* resolve_mod_var(const Scope& scope, const ModVar* var);

template <typename T = ModDef>
const T* match_mod_var(const Scope& scope, const ModVar* var) {
    auto def = lookup_mod_var(scope, var);
    if (def)
        return def->isa<T>();
    return nullptr;
}

// ---------------------------------------------------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------------------------------------------------

const Type* lookup_type_var_single(const Scope& scope, const TypeVar* var);

std::tuple<const TypeVar*, const TypeDef*> lookup_type_var(const Scope& scope, const TypeVar* var);

const TypeDef* resolve_type_var(const Scope& scope, const TypeVar* var);

template <typename T = TypeDef>
const T* match_type_var(const Scope& scope, const TypeVar* var) {
    auto [_, def] = lookup_type_var(scope, var);
    if (def) {
        if (auto t = def->isa<T>())
            return t;
        if (auto type_app = def->isa<TypeApp>(); type_app && type_app->applied())
            return match_type_var<T>(scope, type_app->applied());
    }
    return nullptr;
}

std::tuple<const TypeVar*, const Scope&> enter_type_expr_generic(const Scope& scope, TypeExpr expr);

std::tuple<const TypeApp*, const TypeVar*, const Scope&> match_type_app_unapplied_generic(const Scope&, const TypeVar*);

template <typename T = TypeDef>
std::tuple<const TypeApp*, const T*, const Scope&> match_type_app_unapplied(const Scope& scope, const TypeVar* var) {
    auto [app, body, body_s] = match_type_app_unapplied_generic(scope, var);
    if (auto t = match_type_var<T>(body_s, body->as<TypeVar>())) {
        return { app ? app->as<TypeApp>() : nullptr, t, body_s };
    }
    return { nullptr, nullptr, scope };
}

// ---------------------------------------------------------------------------------------------------------------------
// Values
// ---------------------------------------------------------------------------------------------------------------------

const ValueDef* lookup_value_var(const Scope& scope, const ValueVar* var);

const ValueDef* resolve_value_var(const Scope& scope, const ValueVar* var);

template <typename T = ValueDef>
const T* match_value_var(const Scope& scope, const ValueVar* var) {
    //auto [_, def] = lookup_value_var(scope, var);
    auto def = lookup_value_var(scope, var);
    if (def) {
        return def->isa<T>();
    }
    return nullptr;
}

}

#endif
