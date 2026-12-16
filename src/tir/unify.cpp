#include "artic/tir/unify.h"

#include "artic/tir/inspect.h"
#include "artic/tir/builder.h"

namespace artic::tir {

const TypeVar* join_types(Builder& b, const TypeVar* lhs, const TypeVar* other) {
    if (is_subtype(lhs, other))
        return other;
    if (is_subtype(other, lhs))
        return lhs;
    return b.top_type();
}

template<typename T>
T* is_unifiable_variable(const Var* var, std::vector<std::unique_ptr<UnifyFrame>>& frames) {
    for (auto& frame : frames) {
        if (!frame->ctor)
            continue;
        for (size_t i = 0; i < frame->unified.size(); i++) {
            auto param = frame->ctor->params[i];
            if (param == var) {
                return frame->unified[i]->isa<T>();
            }
        }
    }
    return nullptr;
}

bool unify_vars(const Var* a, const Var* b, UnifyState* us) {
    assert(a->kind() == b->kind());
    if (a->kind() == NodeKind::Type) {
        return unify_types(a->as<TypeVar>(), b->as<TypeVar>(), us);
    }
    if (a->kind() == NodeKind::Module) {
        return unify_modules(a->as<ModVar>(), b->as<ModVar>(), us);
    }
    auto [a_var, _]  = lookup_var(*a->binder, a);
    auto [b_var, _2]  = lookup_var(*b->binder, b);

    if (a_var == b_var)
        return true;

    // if (us) {
    //     if (auto unify_a = is_unifiable_variable<UnifyVarDefault>(a, us->sub)) {
    //         if (unify_a->result)
    //             if (unify_vars(unify_a->result, b, us))
    //                 return true;
    //     }
    //     if (auto unify_b = is_unifiable_variable<UnifyVarDefault>(b, us->super)) {
    //         if (unify_b->result)
    //             if (unify_vars(a, unify_b->result, us))
    //                 return true;
    //     }
    // }

    return false;
}

/*UnifyVarDefault::UnifyVarDefault(NodeKind kind) : UnifyVar(kind) {

}

bool UnifyVarDefault::constrain(const Var* var) {
    if (result) {
        if (!unify_vars(result, var, nullptr))
            return false;
    }
    result = var;
    return true;
}

const Var* UnifyVarDefault::resolve() const {
    return result;
}

std::unique_ptr<UnifyVar> UnifyVarDefault::clone(Builder&) {
    auto uvar = std::make_unique<UnifyVarDefault>(this->kind);
    uvar->result = result;
    return uvar;
}*/

UnifyModVar::UnifyModVar(Builder& builder, const SigVar* sig) : UnifyVar(NodeKind::Module), signature(sig) {

}

bool UnifyModVar::constrain(const Var* var, UnifyState& us) {
    if (result) {
        if (!unify_vars(result, var, &us))
            return false;
    }
    auto mod_var = var->as<ModVar>();
    //bool constraints_ok = true;
    // UnifyState other_us(us.builder);
    result = mod_var;
    validate_constraints(us);
    return true;
}


bool UnifyModVar::constrain_member(const Key* key, const Var* var, UnifyState& us) {
    constraints.push_back({key, var});
    if (result)
        return validate_constraints(us);
    return true;
}

bool UnifyModVar::validate_constraints(UnifyState& us) const {
    assert(result);
    auto mod_var = result->as<ModVar>();
    bool constraints_ok = enter_incomplete_signatures(false, false, *mod_var->signature()->binder, mod_var->signature(), us, [&](const Scope& scope, const SigVar* inner_sig, UnifyState& us2) -> bool {
        if (auto mod_sig = match_sig_var<ModSignature>(scope, inner_sig)) {
            for (auto& constraint : constraints) {
                auto [key, var] = constraint;
                auto member = mod_sig->lookup(key);
                if (!member)
                    return false;
                if (auto type_sig = match_sig_var<TypeSignature>(*member->binder, member)) {
                    auto type_var = var->isa<TypeVar>();
                    if (!type_var)
                        return false;
                    if (!type_sig->type)
                        return true;
                    if (unify_types(type_sig->type,type_var, &us2))
                        return true;
                    return false;
                } else {
                    assert(false && "TODO");
                    return false;
                }
            }
            return true;
        }
        return false;
    });
    return constraints_ok;
}

std::tuple<bool, const Var*> UnifyModVar::resolve(UnifyState& us) const {
    if (!result) {
        return {true, nullptr};
    }

    return { validate_constraints(us), result };
}

std::unique_ptr<UnifyVar> UnifyModVar::clone(Builder& builder) {
    auto uvar = std::make_unique<UnifyModVar>(builder, signature);
    uvar->result = result;
    return uvar;
}

/*UnifyVarImplSignature::UnifyVarImplSignature(const Scope& scope, const SigVar* sig, std::shared_ptr<SymbolTable> table) : scope(scope), sig(sig), table(table), UnifyVar(NodeKind::Module) {

}

bool UnifyVarImplSignature::constrain(const Var* var) {
    auto mod_var = var->as<ModVar>();
    if (result) {
        if (!unify_vars(result, var, nullptr))
            return false;
    }
    result = mod_var;
    return true;
}

const ModVar* UnifyVarImplSignature::resolve(UnifyState& us) {
    if (result)
        return result;
    std::shared_ptr<SymbolTable> table = this->table;
    while (table) {
        for (auto [_, symbol] : table->symbols) {
            if (auto mod_decl = symbol.decl->isa<ast::ModDecl>()) {
                if (mod_decl->is_sig)
                    continue;
                // TODO: deal with polymorphic modules
                if (mod_decl->poly_params)
                    continue;

                for (auto [impl, sig] : mod_decl->implemented_signatures) {
                    if (!impl)
                        continue;
                    if (unify_signatures(sig, this->sig, &us)) {
                        return us.builder.mod_cast(this->sig, mod_decl->mod_var);
                        // return mod_decl->mod_var;
                    }
                }
            }
        }
        table = table->parent;
    }
    return nullptr;
}

std::unique_ptr<UnifyVar> UnifyVarImplSignature::clone(Builder&) {
    auto uvis = std::make_unique<UnifyVarImplSignature>(scope, sig, table);
    uvis->result = result;
    return uvis;
}*/

UnifyTypeVar::UnifyTypeVar(Builder& builder) : UnifyVar(NodeKind::Type) {
    bounds = {
        .lower = builder.top_type(),
        .upper = builder.bottom_type(),
    };
}

bool UnifyTypeVar::constrain(const Var* var, UnifyState& us) {
    auto type_var = var->as<TypeVar>();
    return constrain_with_variance(type_var, TypeVariance::Invariant);
}

bool UnifyTypeVar::constrain_with_variance(const TypeVar* var, TypeVariance variance) {
    if (result) {
        switch (variance) {
            case TypeVariance::Covariant: {
                if (!is_subtype(result, var)) {
                    return false;
                }
                break;
            }
            case TypeVariance::Contravariant: {
                if (!is_subtype(var, result)) {
                    return false;
                }
                break;
            }
            case TypeVariance::Invariant: {
                if (!is_subtype(var, result) || !is_subtype(result, var)) {
                    return false;
                }
                break;
            }
            default: assert(false);
        }
        result = var;
    } else {
        result = var;
    }
    return true;
}

std::tuple<bool, const Var*> UnifyTypeVar::resolve(UnifyState&) const {
    return { true, result };
}

std::unique_ptr<UnifyVar> UnifyTypeVar::clone(Builder& builder) {
    auto utv = std::make_unique<UnifyTypeVar>(builder);
    utv->bounds = bounds;
    utv->result = result;
    return utv;
}

std::unique_ptr<UnifyVar> create_unifier(Builder& builder, NodeKind kind) {
    switch (kind) {
        case NodeKind::Type: return std::make_unique<UnifyTypeVar>(builder);
        case NodeKind::Module: return std::make_unique<UnifyModVar>(builder, nullptr);
        default: assert(false);
        //default: return std::make_unique<UnifyVarDefault>(kind);
    }
}

std::unique_ptr<UnifyVar> create_unifier(Builder& builder, const Var* var) {
    switch (var->kind()) {
        case NodeKind::Module: return std::make_unique<UnifyModVar>(builder, var->as<ModVar>()->signature());
        default: return create_unifier(builder, var->kind());
    }
}

UnifyFrame::UnifyFrame(Builder& builder, const Constructor* ctor) : ctor(ctor), ctor_sig(nullptr), unified(Array<std::unique_ptr<UnifyVar>>(ctor->params.size())) {
    for (size_t i = 0; i < ctor->params.size(); i++) {
        unified[i] = create_unifier(builder, ctor->params[i]);
    }
}

UnifyFrame::UnifyFrame(Builder& builder, const CtorSignature* ctor_sig) : ctor(nullptr), ctor_sig(ctor_sig), unified(Array<std::unique_ptr<UnifyVar>>(ctor_sig->dom.size())) {
    for (size_t i = 0; i < ctor_sig->dom.size(); i++) {
        unified[i] = create_unifier(builder, ctor_sig->dom[i]);
    }
}

std::tuple<bool, Array<const Var*>> UnifyFrame::resolve(UnifyState& us, bool require_complete) const {
    bool complete = true;
    Array<const Var*> resolved(unified.size());
    for (size_t i = 0; i < unified.size(); i++) {
        bool ok = true;
        std::tie(ok, resolved[i]) = unified[i]->resolve(us);
        if (!ok)
             return std::make_tuple<bool, Array<const Var*>>(false, std::move(resolved));
        if (require_complete)
            complete &= (resolved[i] != nullptr);
        // assert(resolved[i] && "unification failed");
    }
    return std::make_tuple<bool, Array<const Var*>>(std::move(complete), std::move(resolved));
}

std::unique_ptr<UnifyFrame> UnifyFrame::clone(Builder& builder) {
    auto clone = ctor ? std::make_unique<UnifyFrame>(builder, ctor) : std::make_unique<UnifyFrame>(builder, ctor_sig);
    for (size_t i = 0; i < unified.size(); i++) {
        clone->unified[i] = unified[i]->clone(builder);
    }
    return clone;
}

bool unify_types(const TypeVar* t, const TypeVar* other, UnifyState* us) {
    auto [t_var, t_def] = lookup_type_var(*t->binder, t);
    auto [o_var, o_def] = lookup_type_var(*other->binder, other);

    if (t_var == o_var)
        return true;
    if (t_def && t_def->isa<BottomType>())
        return true;
    if (o_def && o_def->isa<TopType>())
        return true;

    auto other_ptr_type = match_type_var<PtrType>(*other->binder, other);

    // Take the address of values automatically:
    // U <: &T if U <: T (only for generic pointers)
    if (other_ptr_type &&
        !other_ptr_type->is_mut &&
        other_ptr_type->addr_space == 0 &&
        !us && unify_types(t, other_ptr_type->pointee, us))
        return true;

    if (auto ref_type = match_type_var<RefType>(*t->binder, t)) {
        // ref U <: &T if U <: T
        if (other_ptr_type &&
            ref_type->is_compatible_with(other_ptr_type) &&
            unify_types(ref_type->pointee, other_ptr_type->pointee, us))
            return true;
        // ref U <: T if U <: T
        return unify_types(ref_type->pointee, other, us);
    } else if (auto ptr_type = match_type_var<AddrType>(*t->binder, t); ptr_type && other_ptr_type && ptr_type->is_compatible_with(other_ptr_type)) {
        // &U <: &T if U <: T
        // &mut U <: &T if U <: T
        return unify_types(ptr_type->pointee, other_ptr_type->pointee, us);
    } else if (auto sized_array_type = match_type_var<SizedArrayType>(*t->binder, t); sized_array_type && !sized_array_type->is_simd) {
        // [U * N] <: [T] if U <: T
        if (auto other_array_type = match_type_var<UnsizedArrayType>(*other->binder, other))
            return unify_types(sized_array_type->elem, other_array_type->elem, us);
    } else if (auto tuple_type = match_type_var<TupleType>(*t->binder, t)) {
        if (auto other_tuple_type = match_type_var<TupleType>(*other->binder, other);
            other_tuple_type && other_tuple_type->args.size() == tuple_type->args.size()) {
            // (U1, ..., Un) <: (T1, ..., Tn) if U1 <: T1 and ... and Un <: Tn
            for (size_t i = 0, n = tuple_type->args.size(); i < n; ++i) {
                if (!unify_types(tuple_type->args[i], other_tuple_type->args[i], us))
                    return false;
            }
            return true;
            }
    } else if (auto fn_type = match_type_var<FnType>(*t->binder, t)) {
        if (auto other_fn_type = match_type_var<FnType>(*other->binder, other)) {
            // fn (V) -> W <: fn (T) -> U if T <: V and W <: U
            if (us) {
                UnifyState inverted_us = us->flipped();
                // std::swap(inverted_us.sub, inverted_us.super);
                if (!unify_types(other_fn_type->dom, fn_type->dom, &inverted_us))
                    return false;
            } else if (!unify_types(other_fn_type->dom, fn_type->dom, nullptr))
                return false;
            return unify_types(fn_type->codom, other_fn_type->codom, us);
        }
    } else if (auto type_app = match_type_var<TypeApp>(*t->binder, t)) {
        if (auto other_type_app = match_type_var<TypeApp>(*other->binder, other)) {
            if (unify_vars(type_app->applicand(), other_type_app->applicand(), us) && type_app->args.size() == other_type_app->args.size()) {
                bool ok = true;
                for (size_t i = 0, n = type_app->args.size(); i < n; i++) {
                    ok &= unify_vars(type_app->args[i], other_type_app->args[i], us);
                }
                if (ok)
                    return true;
            }
        }

        if (type_app->applied()) {
            if (unify_types(type_app->applied(), other, us))
                return true;
        }
    }

    if (auto other_type_app = match_type_var<TypeApp>(*other->binder, other))
        if (other_type_app->applied() && unify_types(t, other_type_app->applied(), us))
            return true;

    if (us) {
        bool unification_ok = true;
        bool has_unified = false;
        if (auto unify_t = is_unifiable_variable<UnifyTypeVar>(t, us->sub)) {
            has_unified |= true;
            unification_ok &= unify_t->constrain_with_variance(other, TypeVariance::Covariant);
        }
        if (auto unify_other = is_unifiable_variable<UnifyTypeVar>(other, us->super)) {
            has_unified |= true;
            unification_ok &= unify_other->constrain_with_variance(t, TypeVariance::Contravariant);
        }
        if (has_unified && unification_ok)
            return true;

        if (auto mod_access = match_type_var<ModTypeAccess>(*t->binder, t)) {
            if (auto unify_mod = is_unifiable_variable<UnifyModVar>(mod_access->mod, us->sub)) {
                if (unify_mod->result) {
                    auto mod = unify_mod->result;
                    const Scope& scope = *mod->binder;
                    auto [member, member_s] = lookup_module_member(scope, mod->signature(), mod_access->key);
                    assert(member);
                    if (auto sig_type = match_sig_var<TypeSignature>(scope, member)) {
                        if (sig_type->type) {
                            if (unify_types(sig_type->type, other, us))
                                return true;
                            // assert(scope.is_in_scope(sig_type->type));
                            // return sig_type->type;
                        }
                    }
                } else {
                    if (unify_mod->constrain_member(mod_access->key, other, *us))
                        return true;
                }

                // if (unify_mod->signature) {
                //     if (enter_incomplete_signatures(true, *unify_mod->signature->binder, unify_mod->signature, *us, [&](const Scope& scope, const SigVar* inner_sig) -> bool {
                //         //if (auto sig_mod = match_sig_var<ModSignature>(scope, inner_sig)) {
                //         auto [found, scope2] = lookup_module_member(scope, inner_sig, mod_access->key);
                //         if (!found)
                //             return false;
                //         if (unify_types())
                //         //}
                //         return false;
                //     })) {
                //         return true;
                //     }
                // }
            }
        }

        if (auto other_mod_access = match_type_var<ModTypeAccess>(*other->binder, other)) {
            if (auto unify_mod = is_unifiable_variable<UnifyModVar>(other_mod_access->mod, us->super)) {
                if (unify_mod->result) {
                    auto mod = unify_mod->result;
                    const Scope& scope = *mod->binder;
                    auto [member, member_s] = lookup_module_member(scope, mod->signature(), other_mod_access->key);
                    assert(member);
                    if (auto sig_type = match_sig_var<TypeSignature>(scope, member)) {
                        if (sig_type->type) {
                            if (unify_types(t, sig_type->type, us))
                                return true;
                            // assert(scope.is_in_scope(sig_type->type));
                            // return sig_type->type;
                        }
                    }
                } else {
                    if (unify_mod->constrain_member(other_mod_access->key, other, *us))
                        return true;
                }
            }
        }
    }

    return false;
}

bool module_decls_unify_with(const ModSignature* ms, const ModSignature* other_ms, UnifyState* us) {
    if (ms->nominal != other_ms->nominal)
        return false;
    if (ms->nominal)
        return ms == other_ms;
    for (auto [key, super_elem] : other_ms->elems) {
        auto sig = ms->lookup(key);
        if (!sig) {
            // if (diagnose) diagnose->note("missing member '{}'", key->name);
            return false;
        }
        // and we must fit their types
        if (!unify_signatures(sig, super_elem, us))
            return false;
    }
    return true;
}

bool unify_signatures(const SigVar* s, const SigVar* other, UnifyState* us) {
    auto [s_var, t_def] = lookup_var(*s->binder, s);
    auto [o_var, o_def] = lookup_var(*other->binder, other);

    if (s_var == o_var)
        return true;

    if (auto vs = match_sig_var<ValueSignature>(*s->binder, s)) {
        if (auto other_vs = match_sig_var<ValueSignature>(*other->binder, other)) {
            return unify_types(vs->value_type, other_vs->value_type, us);
        }
    } else if (auto ts = match_sig_var<TypeSignature>(*s->binder, s)) {
        if (auto other_ts = match_sig_var<TypeSignature>(*other->binder, other)) {
            if (!other_ts->type)
                return true;
            if (!ts->type)
                return false;
            return unify_types(ts->type, other_ts->type, us);
        }
    } else if (auto ms = match_sig_var<ModSignature>(*s->binder, s)) {
        if (auto other_ms = match_sig_var<ModSignature>(*other->binder, other)) {
            if (module_decls_unify_with(ms, other_ms, us))
                return true;
        }
        for (auto supersig : ms->implements) {
            if (unify_signatures(supersig, other, us))
                return true;
        }
    } else if (auto cs = match_sig_var<CtorSignature>(*s->binder, s)) {
        if (auto other_cs = match_sig_var<CtorSignature>(*other->binder, other)) {
            if (other_cs->codom.index() != cs->codom.index())
                return false;
            if (auto other_kind = std::get_if<NodeKind>(&other_cs->codom)) {
                if (*other_kind != std::get<NodeKind>(cs->codom))
                    return false;
            } else {
                auto codom = std::get<const SigVar*>(cs->codom);
                auto other_codom = std::get<const SigVar*>(other_cs->codom);
                if (!unify_signatures(codom, other_codom, us))
                    return false;
            }
            if (other_cs->dom.size() != cs->dom.size())
                return false;
            // inverse relationship for "functions"
            for (size_t i = 0; i < other_cs->dom.size(); i++) {
                if (other_cs->dom[i] != cs->dom[i])
                    return false;
            }
            return true;
        }
    } else if (auto sig_app = match_sig_var<SigApp>(*s->binder, s)) {
        if (auto other_app = match_sig_var<SigApp>(*other->binder, other)) {
            if (unify_vars(sig_app->applicand(), other_app->applicand(), us) && sig_app->args.size() == other_app->args.size()) {
                bool ok = true;
                for (size_t i = 0, n = sig_app->args.size(); i < n; i++) {
                    ok &= unify_vars(sig_app->args[i], other_app->args[i], us);
                }
                if (ok)
                    return true;
            }
        }
    }

    // if (auto other_app = match_sig_var<SigApp>(*other->binder, other)) {
    //     if (unify_signatures(s, other_app->applied()->as<SigVar>(), us))
    //         return true;
    // }
    // if (auto s_app = match_sig_var<SigApp>(*s->binder, s)) {
    //     if (unify_signatures(s_app->applied()->as<SigVar>(), other, us))
    //         return true;
    // }

    if (us) {
        if (auto incomplete = match_sig_var<IncompleteSignature>(*other->binder, other); incomplete) {
            auto ctor = match_ctor_var<SignatureConstructor>(*incomplete->ctor->binder, incomplete->ctor);
            assert(ctor);
            auto [body, body_s] = ctor->peek_body();
            auto body_sig = body->as<SigVar>();
            us->super.push_back(std::make_unique<UnifyFrame>(us->builder, ctor));
            auto& frame = *us->super.back();
            auto unified = unify_signatures(s, body_sig, us);
            if (!unified) {
                us->super.pop_back();
                return false;
            }
            auto [ok, resolved] = frame.resolve(*us, false);
            us->super.pop_back();
            // other = b.sig_app(incomplete->ctor, resolved);
            if (ok)
                return true;
        }

        if (auto incomplete = match_sig_var<IncompleteSignature>(*s->binder, s); incomplete) {
            auto ctor = match_ctor_var<SignatureConstructor>(*incomplete->ctor->binder, incomplete->ctor);
            assert(ctor);
            auto [body, body_s] = ctor->peek_body();
            auto body_sig = body->as<SigVar>();
            us->sub.push_back(std::make_unique<UnifyFrame>(us->builder, ctor));
            auto& frame = *us->sub.back();
            auto unified = unify_signatures(body_sig, other, us);
            if (!unified) {
                us->sub.pop_back();
                return false;
            }
            auto [ok, resolved] = frame.resolve(*us, false);
            us->sub.pop_back();
            // other = b.sig_app(incomplete->ctor, resolved);
            if (ok)
                return true;
        }
    }

    return false;
}

bool unify_modules(const ModVar* s, const ModVar* other, UnifyState* us) {
    auto [s_var, t_def] = lookup_var(*s->binder, s);
    auto [o_var, o_def] = lookup_var(*other->binder, other);

    if (s_var == o_var)
        return true;

    if (auto app = match_mod_var<ModApp>(*s->binder, s)) {
        if (auto other_app = match_mod_var<ModApp>(*other->binder, other)) {
            if (unify_vars(app->applicand(), other_app->applicand(), us) && app->args.size() == other_app->args.size()) {
                bool ok = true;
                for (size_t i = 0, n = app->args.size(); i < n; i++) {
                    ok &= unify_vars(app->args[i], other_app->args[i], us);
                }
                if (ok)
                    return true;
            }
        }
    }


    if (us) {
        bool unification_ok = true;
        bool has_unified = false;
        if (auto unify_t = is_unifiable_variable<UnifyVar>(s, us->sub)) {
            has_unified |= true;
            unification_ok &= unify_t->constrain(other, *us);
        }
        if (auto unify_other = is_unifiable_variable<UnifyVar>(other, us->super)) {
            has_unified |= true;
            unification_ok &= unify_other->constrain(s, *us);
        }
        if (has_unified && unification_ok)
            return true;
    }

    return false;
}

std::unique_ptr<UnifyState> UnifyState::clone() {
    auto clone = std::make_unique<UnifyState>(builder);
    for (auto& frame : sub)
        clone->sub.push_back(frame->clone(builder));
    for (auto& frame : super)
        clone->super.push_back(frame->clone(builder));
    return clone;
}

bool enter_incomplete_signatures(bool sub_super, bool require_complete, const Scope& scope, const SigVar* var, UnifyState& us, std::function<bool(const Scope&, const SigVar*, UnifyState&)> f) {
    auto& stack = sub_super ? us.super : us.sub;
    if (auto incomplete = match_sig_var<IncompleteSignature>(*var->binder, var)) {
        auto ctor = match_ctor_var<SignatureConstructor>(*incomplete->ctor->binder, incomplete->ctor);
        assert(ctor);
        auto [body, body_s] = ctor->peek_body();
        auto body_sig = body->as<SigVar>();
        stack.push_back(std::make_unique<UnifyFrame>(us.builder, ctor));
        auto& frame = *stack.back();
        if (!enter_incomplete_signatures(sub_super, require_complete, body_s, body_sig, us, f)) {
            stack.pop_back();
            return false;
        }
        auto [ok, _] = frame.resolve(us, require_complete);
        stack.pop_back();
        return ok;
    } else {
        return f(scope, var, us);
    }
}

bool is_subtype(const TypeVar* t, const TypeVar* other) {
    return unify_types(t, other, nullptr);
}

bool signature_implements(const SigVar* s, const SigVar* other) {
    return unify_signatures(s, other, nullptr);
}

bool can_unify_signatures(Builder& b, const SigVar* s, const SigVar* other) {
    UnifyState us(b);

    return unify_signatures(s, other, &us);
}

}
