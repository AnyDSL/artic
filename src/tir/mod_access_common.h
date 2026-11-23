#ifndef ARTIC_TIR_MOD_ACCESS_COMMON_H
#define ARTIC_TIR_MOD_ACCESS_COMMON_H

#include "artic/tir/inspect.h"
#include "artic/tir/builder.h"

namespace artic::tir {

struct ReverseIncompleteVars {
    Builder& builder;
    std::unordered_map<const TypeVar*, const TypeVar*> type_access;

    ReverseIncompleteVars(Builder& builder) : builder(builder) {}

    void visit(const Scope& scope, const ModVar* access_through, const ModVar* inspect) {
        if (auto module = match_mod_var<Module>(scope, inspect)) {
            for (auto [key, var] : module->decls) {
                if (auto type_var = var->isa<TypeVar>()) {
                    auto acc = builder.mod_type_access(access_through, key);
                    type_access[type_var] = acc;
                }
                // TODO: maybe visit children modules too?
            }
        } else if (auto app = match_mod_var<ModApp>(scope, inspect)) {
            auto ctor = match_ctor_var<ModCtor>(scope, app->applicand_);
            visit(ctor->scope, access_through, ctor->body_expr());
        } else {
            assert(false);
        }
    }

    void visit(const Scope& scope, const ModVar* mod, ModExpr expr) {
        if (auto is_letrec = std::get_if<const LetRecMod*>(&expr)) {
            auto letrec = *is_letrec;
            visit(letrec->scope, mod, letrec->body_expr());
            return;
        }
        auto var = std::get<const ModVar*>(expr);
        visit(scope, mod, var);
    }

    void visit(const Scope& scope, const ModVar* mod, const SigVar* sig_var) {
        if (auto mod_sig = match_sig_var<ModSignature>(scope, sig_var)) {
            for (auto [key, var] : mod_sig->elems) {
                if (auto type_sig = match_sig_var<TypeSignature>(scope, var)) {
                    if (type_sig->type) {
                        auto acc = builder.mod_type_access(mod, key);
                        type_access[type_sig->type] = acc;
                        auto [other_var, _] = lookup_var(*type_sig->type->binder, type_sig->type);
                        type_access[other_var->as<TypeVar>()] = acc;
                    }
                }
                // TODO: maybe visit children modules too?
            }
        } else if (auto incomplete_sig = match_sig_var<IncompleteSignature>(scope, sig_var)) {
            auto ctor = match_ctor_var<SignatureConstructor>(scope, incomplete_sig->ctor);
            visit(ctor->scope, mod, ctor->body_expr());
        } else if (auto app = match_sig_var<SigApp>(scope, sig_var)) {
            // auto ctor = match_ctor_var<SignatureConstructor>(scope, app->applicand());
            // visit(ctor->scope, mod, ctor->body_expr());
            assert(app->applied());
            visit(scope, mod, app->applied()->as<SigVar>());
        } else {
            assert(false);
        }
    }

    void visit(const Scope& scope, const ModVar* mod, SigExpr expr) {
        if (auto is_letrec = std::get_if<const LetRecSig*>(&expr)) {
            auto letrec = *is_letrec;
            visit(letrec->scope, mod, letrec->body_expr());
            return;
        }
        auto var = std::get<const SigVar*>(expr);
        visit(scope, mod, var);
    }
};

}

#endif