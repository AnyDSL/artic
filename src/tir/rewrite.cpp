#include "artic/tir/rewrite.h"

#include "artic/tir/scope.h"
#include "artic/tir/type.h"
#include "artic/tir/value.h"

namespace artic {

namespace tir {

void Rewriter::instantiate(Root& dst, const Root& old) {
    LetRecBuilder builder(dst);
    FrameGuard guard(*this, builder);
    dst.root_module = as_mod(builder.finish_module(instantiate_expr(builder, as_modexpr(old.root_module))));
}

/*const Var* Rewriter::instantiate_fold_var(Pending& pending, const Var* ovar) {

}*/

const Var* Rewriter::instantiate_var(const Var* old) {
    assert(&old->arena == &src && "node did not come from source arena!");
    while (old->binder) {
        auto found = old->binder->lookup_var_single(old);
        if (auto var = artic::isa<const Var*>(found)) {
            old = var;
        } else {
            break;
        }
    }

    auto found = lookup(old);
    if (found)
        return found;

    auto maybe_pending = lookup_pending(old);
    if (!maybe_pending) {
        assert(false && "trying to rewrite a variable we haven't seen yet");
        return nullptr;
    }
    Pending pending = *maybe_pending;

    if (auto prim_def = artic::isa<const PrimDef*>(pending.orhs)) {
        auto ndef = rewrite(*pending.dst, prim_def);
        if (auto nvar = artic::isa<const Var*>(ndef)) {
            pending.frame->insert(old, nvar);
            return nvar;
        }
        auto nvar = rebuild_var(*pending.dst, pending.ovar);
        pending.dst->bind(nvar, ndef);
        pending.frame->insert(old, nvar);
        return nvar;
    } else if (auto nominal_def = artic::isa<const NominalDef*>(pending.orhs)) {
        auto nvar = rebuild_var(*pending.dst, pending.ovar);
        if (auto dst_letrec = pending.dst->isa<LetRecBuilder>())
            dst_letrec->reserve_bind(nvar);
        pending.frame->insert(old, nvar);
        pending.dst->bind(nvar, rewrite(*pending.dst, nominal_def));
        pending.frame->pending.erase(old);
        return nvar;
    } else {
        auto var = artic::as_dyn<const Var*>(pending.orhs);
        auto nvar = lookup(var);
        pending.frame->insert(old, nvar);
        assert(nvar);
        return nvar;
    }
}

const Value* Seq::rewrite(Rewriter& r, Builder& builder) const {
    ExprBuilder seq_builder(builder, loc, "seq_expr");
    Rewriter::FrameGuard guard(r, seq_builder);
    for (auto bind : evaluate) {
        const Value* new_value = nullptr; // = r.instantiate_rhs(seq_builder, bind.value)->as<Value>();

        if (auto prim_def = artic::isa<const PrimDef*, const Node*>(bind.value)) {
            assert(false && "putting PrimDef here is a problem.");
        } else if (auto nominal_def = artic::isa<const NominalDef*, const Node*>(bind.value)) {
            auto rewrite_result = r.rewrite(seq_builder, nominal_def);
            new_value = artic::as_dyn<const Value*>(rewrite_result);
        } else {
            auto new_var = r.instantiate_var(artic::as<const ValueVar*>(bind.value));
            r.frame().insert(bind.var, new_var);
            continue;
            // assert(false && "putting variables here is also a problem.");
        }

#ifdef assert
        bool is_ok = !artic::isa<const Def*, const Node*>(new_value) || !artic::as_dyn<const Def*, const Node*>(new_value)->bound_to;
        assert(is_ok && "Seq entries must be Defs and they must have not been bound elsewhere before.");
#endif
        auto new_var = seq_builder.bind_value(new_value);
        r.frame().insert(bind.var, new_var);
    }
    LetRecBuilder letrec_builder(seq_builder, "seq_final");
    Rewriter::FrameGuard tail_guard(r, letrec_builder);
    return as_value(seq_builder.finish(loc, letrec_builder.finish_value(r.instantiate_expr(letrec_builder, yield))));
}

const Node* Rewriter::instantiate_expr(Builder& b, const Node* must_be_expr) {
    if (auto value = artic::isa<const Value*>(must_be_expr))
        return as_value(instantiate_expr(b, as_valueexpr(value)));
    if (auto type = artic::isa<const Type*>(must_be_expr))
        return as_type(instantiate_expr(b, as_typeexpr(type)));
    if (auto mod = artic::isa<const Mod*>(must_be_expr))
        return as_mod(instantiate_expr(b, as_modexpr(mod)));
    if (auto sig = artic::isa<const Sig*>(must_be_expr))
        return as_sig(instantiate_expr(b, as_sigexpr(sig)));
    assert(false && "not an expr");
}

const Var* Rewriter::rebuild_var(Builder& b, const Var* var) {
    return var->rebuild(*this, b);
}

const TypeVar* PrimType::rewrite(Rewriter&, Builder& b) const {
    return b.prim_type(tag);
}

const TypeVar* NoRetType::rewrite(Rewriter&, Builder& b) const {
    return b.no_ret_type();
}

const TypeVar* TopType::rewrite(Rewriter& r, Builder& b) const {
    return b.top_type();
}

const TypeVar* BottomType::rewrite(Rewriter& r, Builder& b) const {
    return b.bottom_type();
}

const TypeVar* FnType::rewrite(Rewriter& r, Builder& b) const {
    const TypeVar* ndom = r.instantiate_var(dom);
    const TypeVar* ncodom = r.instantiate_var(codom);
    return b.fn_type(ndom, ncodom);
}

const TypeVar* TupleType::rewrite(Rewriter& r, Builder& b) const {
    Array<const TypeVar*> elems(this->args.size());
    for (size_t i = 0; i < elems.size(); ++i) {
        elems[i] = r.instantiate_var(this->args[i]);
    }
    return b.tuple_type(elems);
}

const StructType* StructType::rewrite(Rewriter& r, Builder&) const {
    auto ns = r.unsafe_builder().struct_type(loc, decl);
    //r.insert(this, ns);
    for (auto elem : members) {
        ns->members.push_back(r.instantiate_var(elem));
    }
    return ns;
}

const EnumType* EnumType::rewrite(Rewriter& r, Builder&) const {
    auto ne = r.unsafe_builder().enum_type(loc, decl);
    //r.insert(this, ne);
    for (auto elem : members) {
        ne->members.push_back(r.instantiate_var(elem));
    }
    return ne;
}

const ExtType* ExtType::rewrite(Rewriter& r, Builder&) const {
    auto next = r.unsafe_builder().ext_type(loc, decl);
    //r.insert(this, ne);
    for (auto elem : args) {
        next->args.push_back(r.instantiate_var(elem));
    }
    return next;
}

const TypeVar* SizedArrayType::rewrite(Rewriter& r, Builder& b) const {
    return b.sized_array_type(r.instantiate_var(elem), size, is_simd);
}

const TypeVar* UnsizedArrayType::rewrite(Rewriter& r, Builder& b) const {
    return b.unsized_array_type(r.instantiate_var(elem));
}

const TypeVar* PtrType::rewrite(Rewriter& r, Builder& b) const {
    return b.ptr_type(r.instantiate_var(pointee), is_mut, addr_space);
}

const TypeVar* RefType::rewrite(Rewriter& r, Builder& b) const {
    return b.ref_type(r.instantiate_var(pointee), is_mut, addr_space);
}

const TypeVar* TypeVar::rebuild(Rewriter& r, Builder& builder) const {
    return builder.type_var(id);
}

const TypeVar* TypeApp::rewrite(Rewriter& r, Builder& b) const {
    return b.type_app(r.instantiate_var(applicand()), r.instantiate_var_array(args));
}

const TypeVar* ModTypeAccess::rewrite(Rewriter& r, Builder& b) const {
    return b.mod_type_access(r.instantiate_var(mod), r.instantiate_key(key));
}

const TypeVar* TypeError::rewrite(Rewriter& r, Builder& b) const {
    return b.type_error();
}

const Key* Key::rewrite(Rewriter& r) const {
    return r.unsafe_builder().decl_key(name);
}

const ModVar* ModVar::rebuild(Rewriter& r, Builder& builder) const {
    return builder.mod_var(id, r.instantiate_var(signature_), is_impl_param);
}

const SigVar* SigVar::rebuild(Rewriter& r, Builder& builder) const {
    return builder.sig_var(id);
}

const SigVar* SigError::rewrite(Rewriter& r, Builder& b) const {
    return b.sig_error();
}

const Module* Module::rewrite(Rewriter& r, Builder&) const {
    std::unordered_map<const Key*, const Var*> decls;
    for (auto [okey, oval] : this->decls) {
        auto nkey = r.instantiate_key(okey);
        auto nval = r.instantiate_var(oval);
        decls.emplace(nkey, nval);
    }
    return r.unsafe_builder().module(loc, std::move(decls), r.instantiate_var(signature()), decl);
}

const ModCtor* ModCtor::rewrite(Rewriter& r, Builder& builder) const {
    AbstractBuilder ctor_builder(builder, "mod_ctor_abs");
    Rewriter::FrameGuard ctor_guard(r, ctor_builder);
    Array<const Var*> params(this->params.size());
    for (size_t i = 0; i < params.size(); i++) {
        r.frame().insert(this->params[i], params[i] = r.rebuild_var(builder, this->params[i]));
        ctor_builder.register_var(params[i]);
    }
    auto body_builder = LetRecBuilder(ctor_builder, "mod_ctor_body");
    Rewriter::FrameGuard body_guard(r, body_builder);
    return r.unsafe_builder().mod_ctor(loc, ctor_builder.scope, params, body_builder.finish_module(r.instantiate_expr(body_builder, body_expr())));
}

const Node* TypeCtor::rewrite(Rewriter& r, Builder& builder) const {
    AbstractBuilder ctor_builder(builder, "type_ctor_abs");
    Rewriter::FrameGuard ctor_guard(r, ctor_builder);
    Array<const Var*> params(this->params.size());
    for (size_t i = 0; i < params.size(); i++) {
        r.frame().insert(this->params[i], params[i] = r.rebuild_var(builder, this->params[i]));
        ctor_builder.register_var(params[i]);
    }
    auto body_builder = LetRecBuilder(ctor_builder, "type_ctor_body");
    Rewriter::FrameGuard body_guard(r, body_builder);
    return r.unsafe_builder().type_ctor(loc, ctor_builder.scope, transparent, params, body_builder.finish_type(r.instantiate_expr(body_builder, body_expr())));
}

const Node* ValueCtor::rewrite(Rewriter& r, Builder& builder) const {
    AbstractBuilder ctor_builder(builder, "value_ctor_abs");
    Rewriter::FrameGuard ctor_guard(r, ctor_builder);
    Array<const Var*> params(this->params.size());
    for (size_t i = 0; i < params.size(); i++) {
        r.frame().insert(this->params[i], params[i] = r.rebuild_var(builder, this->params[i]));
        ctor_builder.register_var(params[i]);
    }
    auto body_builder = LetRecBuilder(ctor_builder, "value_ctor_body");
    Rewriter::FrameGuard body_guard(r, body_builder);
    return r.unsafe_builder().value_ctor(loc, ctor_builder.scope, params, body_builder.finish_value(r.instantiate_expr(body_builder, body_expr())));
}

const Node* ConstructorConstructor::rewrite(Rewriter& r, Builder& builder) const {
    AbstractBuilder ctor_builder(builder, "ctor_ctor_abs");
    Rewriter::FrameGuard ctor_guard(r, ctor_builder);
    Array<const Var*> params(this->params.size());
    for (size_t i = 0; i < params.size(); i++) {
        r.frame().insert(this->params[i], params[i] = r.rebuild_var(builder, this->params[i]));
        ctor_builder.register_var(params[i]);
    }
    auto body_builder = LetRecBuilder(ctor_builder, "ctor_ctor_body");
    Rewriter::FrameGuard body_guard(r, body_builder);
    return r.unsafe_builder().ctor_ctor(loc, ctor_builder.scope, transparent, params, body_builder.finish_ctor(r.instantiate_expr(body_builder, body_expr())));
}

const Ctor* LetRecCtor::rewrite(Rewriter& r, Builder& b) const {
    LetRecBuilder& builder = *b.as<LetRecBuilder>();
    r.record_letrec(builder, this);
    return as_ctor(r.instantiate_expr(builder, body_expr()));
}

const CtorVar* CtorVar::rebuild(Rewriter& r, Builder& builder) const {
    return builder.ctor_var(id, r.instantiate_var(ctor_sig));
}

const ModVar* ModApp::rewrite(Rewriter& r, Builder& b) const {
    auto nargs = r.instantiate_var_array(args);
    return b.mod_app(r.instantiate_var(applicand()), nargs);
}

const ModVar* ModModAccess::rewrite(Rewriter& r, Builder& b) const {
    return b.mod_mod_access(r.instantiate_var(mod), r.instantiate_key(key));
}

const ModVar* ModError::rewrite(Rewriter& r, Builder& b) const {
    return b.mod_error();
}

void Rewriter::record_letrec(Builder& builder, const LetRec* old) {
    LetRecBuilder& target = builder.enclosing_let_rec();
    for (auto [ovar, oval] : old->vars) {
        //auto var = rebuild_var(builder, ovar);
        state.top().pending[ovar] = Pending {
            .ovar = ovar,
            .orhs = oval,
            .dst = &target,
            .frame = &state.top()
        };
        //insert(ovar, var);
        //target.tie_var(var);
    }
    // for (auto [ovar, oval] : old->vars) {
    //     auto var = lookup(ovar)->as<Var>();
    //     auto val = instantiate(oval, false);
    //     target.bind(var, val);
    // }
}

void Rewriter::record_letrec(Builder& builder, const LetRecBuilder& src) {
    LetRecBuilder& target = builder.enclosing_let_rec();
    for (auto ovar : src.contents) {
        auto oval = src.scope.lookup_var_single(ovar);
        state.top().pending[ovar] = Pending {
            .ovar = ovar,
            .orhs = oval,
            .dst = &target,
            .frame = &state.top()
        };
    }
}

const Mod* LetRecMod::rewrite(Rewriter& r, Builder& b) const {
    LetRecBuilder& builder = *b.as<LetRecBuilder>();
    r.record_letrec(builder, this);
    return as_mod(r.instantiate_expr(builder, body_expr()));
}

const Type* LetRecType::rewrite(Rewriter& r, Builder& b) const {
    LetRecBuilder& builder = *b.as<LetRecBuilder>();
    r.record_letrec(builder, this);
    return as_type(r.instantiate_expr(builder, body_expr()));
}

const Value* LetRecValue::rewrite(Rewriter& r, Builder& b) const {
    LetRecBuilder& builder = *b.as<LetRecBuilder>();
    r.record_letrec(builder, this);
    return as_value(r.instantiate_expr(builder, body_expr()));
}

ValueExpr Rewriter::instantiate_expr(Builder& b, ValueExpr old) {
    if (auto is_letrec = std::get_if<const LetRecValue*>(&old)) {
        return as_valueexpr((*is_letrec)->rewrite(*this, b));
    }
    if (auto is_seq = std::get_if<const Seq*>(&old)) {
        return as_valueexpr((*is_seq)->rewrite(*this, b));
    }
    return as_valueexpr(instantiate_var(std::get<const ValueVar*>(old)));
}

TypeExpr Rewriter::instantiate_expr(Builder& b, TypeExpr old) {
    if (auto is_letrec = std::get_if<const LetRecType*>(&old)) {
        return as_typeexpr((*is_letrec)->rewrite(*this, b));
    }
    return as_typeexpr(instantiate_var(std::get<const TypeVar*>(old)));
}

ModExpr Rewriter::instantiate_expr(Builder& b, ModExpr old) {
    if (auto is_letrec = std::get_if<const LetRecMod*>(&old)) {
        return as_modexpr((*is_letrec)->rewrite(*this, b));
    }
    return as_modexpr(instantiate_var(std::get<const ModVar*>(old)));
}

SigExpr Rewriter::instantiate_expr(Builder& b, SigExpr old) {
    if (auto is_letrec = std::get_if<const LetRecSig*>(&old)) {
        return as_sigexpr((*is_letrec)->rewrite(*this, b));
    }
    return as_sigexpr(instantiate_var(std::get<const SigVar*>(old)));
}

CtorExpr Rewriter::instantiate_expr(Builder& b, CtorExpr old) {
    if (auto is_letrec = std::get_if<const LetRecCtor*>(&old)) {
        return as_ctorexpr((*is_letrec)->rewrite(*this, b));
    }
    return as_ctorexpr(instantiate_var(std::get<const CtorVar*>(old)));
}

const ValueVar* ValueApp::rewrite(Rewriter& r, Builder& b) const {
    return b.value_app(r.instantiate_var(applicand()), r.instantiate_var_array(args));
}

const Node* GlobalVariable::rewrite(Rewriter& r, Builder& b) const {
    std::optional<ValueExpr> init;
    if (this->init)
        init = r.instantiate_expr(b, *this->init);
    auto nglobal = r.unsafe_builder().global_variable(loc, r.instantiate_var(allocated_type), is_mut, std::move(init), decl);
    if (linkage)
        nglobal->linkage = linkage;
    return nglobal;
}

const Node* LocalVariable::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().local_variable(loc, r.instantiate_var(allocated_type));
}

const ValueVar* ModValueAccess::rewrite(Rewriter& r, Builder& b) const {
    return b.mod_value_access(r.instantiate_var(mod), r.instantiate_key(key));
}

const Node* Function::rewrite(Rewriter& r, Builder& b) const {
    auto nparam = r.rebuild_var(b, param)->as<ValueVar>();
    auto ncodom = r.instantiate_var(codom);

    AbstractBuilder fn_builder(b, "fn_abs["+std::to_string(param->gid)+"]");
    Rewriter::FrameGuard fn_guard(r, fn_builder);
    fn_builder.register_var(nparam);
    auto nfn = r.unsafe_builder().function(loc, nparam, fn_builder.scope, ncodom, decl);
    //r.insert(this, nfn);
    r.frame().insert(param, nparam);
    if (body_) {
        LetRecBuilder builder(fn_builder, "fn_body_letrec");
        Rewriter::FrameGuard guard(r, builder);
        nfn->set_body(fn_builder, builder.finish_value(r.instantiate_expr(builder, *body_)));
    }
    if (filter_) {
        LetRecBuilder builder(fn_builder, "fn_filter_letrec");
        Rewriter::FrameGuard guard(r, builder);
        nfn->set_filter(fn_builder, builder.finish_value(r.instantiate_expr(builder, *filter_)));
    }
    if (linkage)
        nfn->linkage = linkage;
    return nfn;
}

const ValueVar* Unit::rewrite(Rewriter& r, Builder& b) const {
    return b.unit();
}

const ValueVar* ErrorValue::rewrite(Rewriter& r, Builder& b) const {
    return b.error_value(r.instantiate_var(type()));
}

const ValueVar* ValueVar::rebuild(Rewriter& r, Builder& builder) const {
    return builder.value_var(id, r.instantiate_var(type_));
}

const Node* Call::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().call(loc, r.instantiate_var(callee), r.instantiate_var(arg));
}

const Node* ImplicitCast::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().implicit_cast(loc, r.instantiate_var(src), r.instantiate_var(type_));
}

const Node* Cast::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().cast(loc, r.instantiate_var(src), r.instantiate_var(type_));
}

const ValueVar* TypedLiteral::rewrite(Rewriter& r, Builder& b) const {
    return b.typed_literal(value, r.instantiate_var(type_));
}

const ValueVar* Undef::rewrite(Rewriter& r, Builder& b) const {
    return b.undef(r.instantiate_var(type_));
}

const Node* Agg::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().agg(loc, r.instantiate_var(type_), r.instantiate_var_array(args));
}

const Node* Repeat::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().repeat(loc, r.instantiate_var(type_), r.instantiate_var(elem));
}

const Node* Extract::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().extract(loc, r.instantiate_var(src), r.instantiate_var(idx));
}

const Node* Insert::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().insert(loc, r.instantiate_var(src), r.instantiate_var(idx), r.instantiate_var(elem));
}

const Node* Variant::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().variant(loc, r.instantiate_var(type()), index, r.instantiate_var(elem));
}

const Node* VariantIndex::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().variant_index(loc, r.instantiate_var(src));
}

const Node* VariantExtract::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().variant_extract(loc, r.instantiate_var(src), index);
}

const Node* Proj::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().proj(loc, r.instantiate_var(src), r.instantiate_var(idx));
}

const Node* UnOp::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().unop(loc, tag, r.instantiate_var(arg));
}

const Node* BinOp::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().binop(loc, tag, r.instantiate_var(lhs), r.instantiate_var(rhs));
}

const Node* MemOp::rewrite(Rewriter& r, Builder& b) const {
    return r.unsafe_builder().memop(loc, tag, r.instantiate_var(ptr), r.instantiate_var_array(ops));
}

const Node* Builtin::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().builtin(loc, tag, r.instantiate_var_array(args));
}

const Node* MathOp::rewrite(Rewriter& r, Builder&) const {
    return r.unsafe_builder().mathop(loc, tag, r.instantiate_var_array(args));
}

const Node* Asm::rewrite(Rewriter& r, Builder& b) const {
    Array<Constr> nins(ins.size());
    for (size_t i = 0; i < nins.size(); ++i) {
        nins[i] = Constr {
            .loc = ins[i].loc,
            .name = ins[i].name,
            .expr = r.instantiate_var(ins[i].expr)
        };
    }
    Array<Constr> nouts(outs.size());
    for (size_t i = 0; i < nouts.size(); ++i) {
        nouts[i] = Constr {
            .loc = outs[i].loc,
            .name = outs[i].name,
            .expr = r.instantiate_var(outs[i].expr)
        };
    }
    return b.unsafe().ass(loc, src, nins, nouts, clobs, opts);
}

const Node* Block::rewrite(Rewriter& r, Builder& b) const {
    LetRecBuilder builder(b, "block_builder");
    return r.unsafe_builder().block(loc, builder.finish_value(r.instantiate_expr(builder, expr)));
}

const Node* Branch::rewrite(Rewriter& r, Builder& b) const {
    return r.unsafe_builder().branch(loc, r.instantiate_var(cond), r.instantiate_fn(b, true_branch), r.instantiate_fn(b, else_branch));
}

const Match::Ptrn* Match::Ptrn::rewrite(Rewriter& r) const {
    if (variant_index) {
        return r.unsafe_builder().variant_match_ptrn(r.instantiate_var(type), *variant_index, sub_ptrn ? r.instantiate_ptrn(sub_ptrn) : nullptr);
    } else if (elem_ptrns) {
        std::vector<std::tuple<size_t, const Ptrn*>> new_array;
        for (auto& [idx, old] : *elem_ptrns) {
            new_array.emplace_back(idx, r.instantiate_ptrn(old));
        }
        return r.unsafe_builder().compound_match_ptrn(r.instantiate_var(type), new_array, sub_ptrn ? r.instantiate_ptrn(sub_ptrn) : nullptr);
    } else if (literal) {
        return r.unsafe_builder().literal_match_ptrn(r.instantiate_var(type), *literal, sub_ptrn ? r.instantiate_ptrn(sub_ptrn) : nullptr);
    } else {
        return r.unsafe_builder().trivial_match_ptrn(r.instantiate_var(type));
    }
}

const Node* Match::rewrite(Rewriter& r, Builder& b) const {
    std::vector<Case> ncases;
    for (size_t i = 0; i < cases.size(); i++) {
        ncases.emplace_back(cases[i].loc, r.instantiate_ptrn(cases[i].ptrn), r.instantiate_fn(b, cases[i].branch));
    }
    return r.unsafe_builder().match(loc, r.instantiate_var(value), ncases);
}

const Node* Switch::rewrite(Rewriter& r, Builder& b) const {
    Array<Case> ncases(cases.size());
    for (size_t i = 0; i < cases.size(); i++) {
        ncases[i] = Case(r.instantiate_var(cases[i].value), r.instantiate_fn(b, cases[i].branch));
    }
    return r.unsafe_builder().switch_(loc, r.instantiate_var(value), r.instantiate_fn(b, default_case), std::move(ncases));
}

const Node* Control::rewrite(Rewriter& r, Builder& b) const {
    return r.unsafe_builder().control(loc, r.instantiate_fn(b, body));
}

const SigVar* ValueSignature::rewrite(Rewriter& rewriter, Builder& b) const {
    return b.value_signature(rewriter.instantiate_var(value_type));
}

const SigVar* TypeSignature::rewrite(Rewriter& rewriter, Builder& b) const {
    if (type)
        return b.type_signature(rewriter.instantiate_var(type));
    return b.type_signature(nullptr);
}

const SigVar* ModSignature::rewrite(Rewriter& rewriter, Builder& b) const {
    std::unordered_map<const Key*, const SigVar*> nelems;
    for (auto [key, sig] : elems) {
        nelems.emplace(rewriter.instantiate_key(key), rewriter.instantiate_var(sig));
    }
    std::unordered_set<const SigVar*> nimplements;
    for (auto sig : this->implements) {
        nimplements.emplace(rewriter.instantiate_var(sig));
    }
    return b.module_signature(loc, nominal, std::move(nelems), std::move(nimplements));
}

const SigVar* CtorSignature::rewrite(Rewriter& rewriter, Builder& b) const {
    // Array<> new_dom(dom.size());
    // for (size_t i = 0; i < dom.size(); ++i) {
    //     new_dom[i] = rewriter.instantiate_var(dom[i]);
    // }
    if (auto kind = std::get_if<NodeKind>(&codom))
        return b.ctor_signature(dom, *kind);
    else
        return b.ctor_signature(dom, rewriter.instantiate_var(std::get<const SigVar*>(codom)));
}

const SignatureConstructor* SignatureConstructor::rewrite(Rewriter& r, Builder& b) const {
    AbstractBuilder ctor_builder(b, "sig_ctor_abs");
    Rewriter::FrameGuard ctor_guard(r, ctor_builder);
    Array<const Var*> params(this->params.size());
    for (size_t i = 0; i < params.size(); i++) {
        r.frame().insert(this->params[i], params[i] = r.rebuild_var(b, this->params[i]));
        ctor_builder.register_var(params[i]);
    }
    auto body_builder = LetRecBuilder(ctor_builder, "sig_ctor_body");
    Rewriter::FrameGuard body_guard(r, body_builder);
    return r.unsafe_builder().sig_ctor(loc, ctor_builder.scope, params, body_builder.finish_signature(r.instantiate_expr(body_builder, body_expr())));
}

const IncompleteSignature* IncompleteSignature::rewrite(Rewriter& r, Builder& b) const {
    return b.unsafe().incomplete_sig(loc, r.instantiate_var(ctor));
}

const Var* SigApp::rewrite(Rewriter& r, Builder& b) const {
    return b.sig_app(r.instantiate_var(applicand()), r.instantiate_var_array(args));
}

const Sig* LetRecSig::rewrite(Rewriter& r, Builder& b) const {
    LetRecBuilder& builder = *b.as<LetRecBuilder>();
    r.record_letrec(builder, this);
    return as_sig(r.instantiate_expr(builder, body_expr()));
}

}

}
