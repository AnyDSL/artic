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

std::tuple<const SigVar*, const Scope&> lookup_module_member(const Scope& scope, const SigVar* var, const Key* key) {
    auto def = lookup_sig_var(scope, var);
    if (def) {
        if (auto mod_sig = def->isa<ModSignature>()) {
            auto found = mod_sig->lookup(key);
            if (found)
                return { found, scope };
            return { nullptr, scope };
        } else if (auto incomplete = def->isa<IncompleteSignature>()) {
            if (auto ctor = match_ctor_var<SignatureConstructor>(scope, incomplete->ctor)) {
                auto [body_var, body_scope] = ctor->peek_body();
                return lookup_module_member(body_scope, body_var->as<SigVar>(), key);
            }
            assert(false && "incomplete signature but the body wasn't a body ?");
        } else if (auto app = def->isa<SigApp>()) {
            if (auto ctor = match_ctor_var<SignatureConstructor>(scope, app->applicand_)) {
                auto [body_var, body_scope] = ctor->peek_body();
                return lookup_module_member(body_scope, body_var->as<SigVar>(), key);
            }
            assert(false);
        } else {
            assert(false && "can't lookup into this kind of signature");
        }
    } else {
        assert(false && "can't lookup into an unknown signature");
    }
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

std::tuple<const TypeVar*, const Scope&> search_type_in_module_path(const Scope& scope, const ModVar* var, std::vector<const Key*> keys);

std::tuple<const TypeVar*, const Scope&> search_type_in_module_path(const Scope& scope, ModExpr expr, std::vector<const Key*> keys) {
    if (auto is_let_rec = std::get_if<const LetRecMod*>(&expr)) {
        auto let_rec = *is_let_rec;
        return search_type_in_module_path(let_rec->scope, let_rec->body_expr(), keys);
    }
    auto old_user_ty_var = std::get<const ModVar*>(expr);
    return search_type_in_module_path(scope, old_user_ty_var, keys);
}

std::tuple<const TypeVar*, const Scope&> search_type_in_module_path(const Scope& scope, const ModVar* var, std::vector<const Key*> keys) {
    if (auto mma = match_mod_var<ModModAccess>(scope, var)) {
        keys.push_back(mma->key);
        return search_type_in_module_path(scope, mma->mod, keys);
    }
    if (auto app = match_mod_var<ModApp>(scope, var)) {
        auto mod_ctor = match_ctor_var<ModCtor>(scope, app->applicand_);
        return search_type_in_module_path(mod_ctor->scope, mod_ctor->body_expr(), keys);
    }
    if (auto module = match_mod_var<Module>(scope, var)) {
        assert(keys.size() > 0);
        auto found = module->lookup(keys.back());
        keys.pop_back();
        assert(found);
        if (keys.empty())
            return { found->as<TypeVar>(), scope };
        else
            return search_type_in_module_path(scope, found->as<ModVar>(), keys);
    }
    assert("unbound or unhandled module def");
}

std::tuple<const TypeApp*, const TypeVar*, const Scope&> match_type_app_unapplied_generic(const Scope& scope, const TypeVar* var) {
    if (auto mta = match_type_var<ModTypeAccess>(scope, var)) {
        auto [tv, tv_scope] = search_type_in_module_path(scope, mta->mod, { mta->key });
        return match_type_app_unapplied_generic(tv_scope, tv);
    }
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
