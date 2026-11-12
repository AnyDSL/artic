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

bool unify_vars(const Var* a, const Var* b) {
    auto [a_var, _]  = lookup_var(*a->binder, a);
    auto [b_var, _2]  = lookup_var(*b->binder, b);
    return a_var == b_var;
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

    if (auto implicit = match_type_var<ImplicitParamType>(*other->binder, other))
        return unify_types(t, implicit->underlying, us) || is_unit_type(t);

    auto other_ptr_type = match_type_var<PtrType>(*other->binder, other);

    // Take the address of values automatically:
    // U <: &T if U <: T (only for generic pointers)
    if (other_ptr_type &&
        !other_ptr_type->is_mut &&
        other_ptr_type->addr_space == 0 &&
        unify_types(t, other_ptr_type->pointee, us))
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
            return
                unify_types(other_fn_type->dom, fn_type->dom, us) &&
                unify_types(fn_type->codom, other_fn_type->codom, us);
        }
    } else if (auto type_app = match_type_var<TypeApp>(*t->binder, t)) {
        if (auto other_type_app = match_type_var<TypeApp>(*other->binder, other)) {
            if (unify_vars(type_app->applicand(), other_type_app->applicand()) && type_app->args.size() == other_type_app->args.size()) {
                bool ok = true;
                for (size_t i = 0, n = type_app->args.size(); i < n; i++) {
                    ok &= unify_vars(type_app->args[i], other_type_app->args[i]);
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
        if (unify_types(t, other_type_app->applied(), us))
            return true;

    if (us) {
        for (auto& frame : us->frames) {
            for (size_t i = 0; i < frame->ctor->params.size(); i++) {
                auto param = frame->ctor->params[i];
                if (param == o_var) {
                    if (!frame->unified[i]) {
                        frame->unified[i] = t_var;
                        return true;
                    } else if (unify_types(t_var, frame->unified[i]->as<TypeVar>(), us)) {
                        return true;
                    } else {
                        return false;
                    }
                }
            }
        }
    }

    return false;
}

/*bool unify_type_variables(const TypeVar* sub, const TypeVar* super, UnifyState* us) {
    if (sub->subtype(super))
        return true;

    auto [other_var, def] = lookup_type_var(*super->binder, super);

    return false;
}*/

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
    } else if (auto cs = match_sig_var<CtorSignature>(*s->binder, s)) {
        if (auto other_cs = match_sig_var<CtorSignature>(*other->binder, other)) {
            if (other_cs->codom_kind != cs->codom_kind)
                return false;
            if (other_cs->dom.size() != cs->dom.size())
                return false;
            // inverse relationship for "functions"
            for (size_t i = 0; i < other_cs->dom.size(); i++) {
                if (!unify_signatures(other_cs->dom[i], cs->dom[i], us))
                    return false;
            }
            return true;
        }
    }

    return false;
}

bool is_subtype(const TypeVar* t, const TypeVar* other) {
    return unify_types(t, other, nullptr);
}

bool signature_implements(const SigVar* s, const SigVar* other) {
    return unify_signatures(s, other, nullptr);
}

    bool can_unify_signatures(Builder& b, const SigVar* s, const SigVar* other) {
    UnifyState us {
        .builder = b,
    };

    if (auto incomplete = match_sig_var<IncompleteSignature>(*other->binder, other); incomplete) {
        auto ctor = match_ctor_var<SignatureConstructor>(*incomplete->ctor->binder, incomplete->ctor);
        assert(ctor);
        auto [body, body_s] = ctor->peek_body();
        auto body_sig = body->as<SigVar>();
        UnifyFrame frame {
            .ctor = ctor,
            .unified = Array<const Var*>(ctor->params.size()),
        };
        for (size_t i = 0; i < ctor->params.size(); i++) {
            frame.unified[i] = nullptr;
        }
        us.frames.push_back(&frame);
        auto unified = unify_signatures(s, body_sig, &us);
        us.frames.pop_back();
        if (!unified)
            return false;
        for (size_t i = 0; i < ctor->params.size(); i++) {
            assert(frame.unified[i] && "unification failed");
        }
        other = us.builder.sig_app(incomplete->ctor, frame.unified);
        return true;
    }

    return unify_signatures(s, other, &us);
}

}
