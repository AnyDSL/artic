#include "artic/tir/inspect.h"

namespace artic::tir {

// ---------------------------------------------------------------------------------------------------------------------
// Generic
// ---------------------------------------------------------------------------------------------------------------------

std::tuple<const Var*, const Def*> lookup_var(const Scope& scope, const Var* var) {
    while (true) {
        auto resolved = scope.lookup_var_single(var);
        if (!resolved)
            return { var, nullptr };
        if (auto another_var = artic::isa<const Var*>(resolved))
            var = another_var;
        else
            return { var, artic::as_dyn<const Def*>(resolved) };
    }
}

const Def* resolve_var(const Scope& scope, const Var* var) {
    auto [_, def] = lookup_var(scope, var);
    assert(def);
    return def;
}

// ---------------------------------------------------------------------------------------------------------------------
// Constructors
// ---------------------------------------------------------------------------------------------------------------------

const CtorDef* lookup_ctor_var(const Scope& scope, const CtorVar* var) {
    auto [_, found] = lookup_var(scope, var);
    if (found)
        return found->as<CtorDef>();
    return nullptr;
}

const CtorDef* resolve_ctor_var(const Scope& scope, const CtorVar* var) {
    return resolve_var(scope, var)->as<CtorDef>();
}

std::tuple<const App*, const Var*, const Scope&> match_app_unapplied(const Scope& scope, const Var* var) {
    if (auto app = match_var<App>(scope, var)) {
        auto ctor = resolve_ctor_var(scope, app->applicand());
        auto [body, body_s] = ctor->as<Constructor>()->peek_body();
        return { app, body, body_s };
    }
    return { nullptr, var, scope };
}

// ---------------------------------------------------------------------------------------------------------------------
// Signatures
// ---------------------------------------------------------------------------------------------------------------------

const Sig* lookup_sig_var_single(const Scope& scope, const SigVar* var) {
    auto found = scope.lookup_var_single(var);
    if (found)
        return artic::as_dyn<const Sig*>(found);
    return nullptr;
}

const SigDef* lookup_sig_var(const Scope& scope, const SigVar* var) {
    auto [_, found] = lookup_var(scope, var);
    if (found)
        return found->as<SigDef>();
    return nullptr;
}

const SigDef* resolve_sig_var(const Scope& scope, const SigVar* var) {
    return resolve_var(scope, var)->as<SigDef>();
}

// ---------------------------------------------------------------------------------------------------------------------
// Modules
// ---------------------------------------------------------------------------------------------------------------------

const ModDef* lookup_mod_var(const Scope& scope, const ModVar* var) {
    auto [_, found] = lookup_var(scope, var);
    if (found)
        return found->as<ModDef>();
    return nullptr;
}

const ModDef* resolve_mod_var(const Scope& scope, const ModVar* var) {
    return resolve_var(scope, var)->as<ModDef>();
}

// ---------------------------------------------------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------------------------------------------------

const Type* lookup_type_var_single(const Scope& scope, const TypeVar* var) {
    auto found = scope.lookup_var_single(var);
    if (found)
        return artic::as_dyn<const Type*>(found);
    return nullptr;
}

std::tuple<const TypeVar*, const TypeDef*> lookup_type_var(const Scope& scope, const TypeVar* var) {
    auto [var2, found] = lookup_var(scope, var);
    if (found)
        return { var2->as<TypeVar>(), found->isa<TypeDef>() };
    return { var2->as<TypeVar>(), nullptr };
}

const TypeDef* resolve_type_var(const Scope& scope, const TypeVar* var) {
    return resolve_var(scope, var)->as<TypeDef>();
}

std::tuple<const TypeVar*, const Scope&> enter_type_expr_generic(const Scope& scope, TypeExpr expr) {
    if (auto is_letrec = std::get_if<const LetRecType*>(&expr)) {
        auto letrec = *is_letrec;
        return enter_type_expr_generic(letrec->scope, letrec->body_expr());
    }
    return { std::get<const TypeVar*>(expr), scope };
}

std::tuple<const TypeApp*, const TypeVar*, const Scope&> match_type_app_unapplied_generic(const Scope& scope, const TypeVar* var) {
    auto [app, body, body_scope] = match_app_unapplied(scope, var);
    if (app) {
        auto type_app = app->as<TypeApp>();
        auto [type_var, def_scope] = enter_type_expr_generic(body_scope, as_typeexpr(artic::as_dyn<const TypeVar*>(body)));
        return { type_app, type_var, def_scope };
    }
    return { nullptr, var, scope };
}

// ---------------------------------------------------------------------------------------------------------------------
// Values
// ---------------------------------------------------------------------------------------------------------------------

const ValueDef* lookup_value_var(const Scope& scope, const ValueVar* var) {
    auto [_, def] = lookup_var(scope, var);
    if (def)
        return def->as<ValueDef>();
    return nullptr;
}

const ValueDef* resolve_value_var(const Scope& scope, const ValueVar* var) {
    return resolve_var(scope, var)->as<ValueDef>();
}

}
