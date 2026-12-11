#include "artic/tir/value.h"
#include "artic/tir/inspect.h"
#include "artic/tir/builder.h"
#include "artic/tir/rewrite.h"

#include "mod_access_common.h"

#include "artic/hash.h"

namespace artic {

namespace tir {

const TypeDef* Value::resolve_type(const Scope& s) const {
    return resolve_type_var(s, type());
}

GlobalVariable::GlobalVariable(Builder& builder, NominalLoc loc, const TypeVar* value_type, bool is_mut, std::optional<ValueExpr>&& init, const ast::StaticDecl* decl)
    : ValueDef(builder.arena, builder.enclosing_let_rec().ref_type(value_type, is_mut, 0)), Node(builder.arena), NominalDef(loc), allocated_type(value_type), is_mut(is_mut), init(init), decl(decl) {
    if (this->init)
        assert(is_subtype(as_value(*this->init)->type(), value_type));
}

LocalVariable::LocalVariable(Builder& builder, NominalLoc loc, const TypeVar* allocated_type)
    : ValueDef(builder.arena, builder.enclosing_let_rec().ref_type(allocated_type, true, 0)), Node(builder.arena), NominalDef(loc), allocated_type(allocated_type) {
}

Function::Function(Builder& builder, NominalLoc loc, Scope& scope, const ValueVar* param, const TypeVar* codom, const ast::FnDecl* decl)
    : ValueDef(builder.arena, builder.enclosing_let_rec().fn_type(param->type(), codom)), NominalDef(loc), Node(builder.arena), scope(scope), param(param), codom(codom), decl(decl) {
    assert(scope.is_in_scope(param));
}

void Function::set_body(Builder& builder, ValueExpr body) const {
    assert(!this->body_ && "can't set the body twice!");
    auto fn_t = resolve_type(builder.scope);
    assert(is_subtype(as_value(body)->type(), fn_t->codom));
    this->body_ = body;
}

void Function::set_filter(Builder& builder, ValueExpr filter) const {
    assert(!this->filter_ && "can't set the filer twice!");
    auto fn_t = resolve_type(builder.scope);
    assert(is_subtype(as_value(filter)->type(), builder.enclosing_let_rec().prim_type(ast::PrimType::Bool)));
    this->filter_ = filter;
}

size_t Unit::hash() const {
    return fnv::Hash().combine(67);
}

bool Unit::equals(const Def* n) const {
    if (n->isa<Unit>())
        return true;
    return false;
}

size_t ErrorValue::hash() const {
    return type()->hash();
}

bool ErrorValue::equals(const Def* n) const {
    if (auto other_error = n->isa<ErrorValue>())
        return is_subtype(other_error->type(), type());
    return false;
}

ValueVar::ValueVar(Arena& arena, std::optional<ast::Identifier> id, const TypeVar* type)
    : Value(arena, type), Var(id), Node(arena)
{}

bool ValueVar::can_bind(UnifyState&, const Node* other) const {
    if (auto value = artic::isa<const Value*>(other)) {
        return is_subtype(value->type(), type());
    }
    return false;
}

struct TypeExtractor : public Rewriter {
    LetRecBuilder& dst;
    const Scope& s;
    const Value* xtract;

    FrameGuard root_frame;

    TypeExtractor(LetRecBuilder& dst, const Scope& s, const Value* x) : Rewriter(dst.arena, dst.arena), dst(dst), s(s), xtract(x), root_frame(*this, dst) {}

    const Var* lookup(const Var* var) const override {
        auto done =  Rewriter::lookup(var);
        if (done)
            return done;
        if (!lookup_pending(var))
            return var;
        return nullptr;
    }

    const Node* rewrite(Builder& b, const Def* old) override {
        return old->rewrite(*this, b);
    }

    // enters let-recs recursively until a leaf is found, then rewrites the leaf and all the intermediate definitions as necessary
    const TypeVar* extract_type(ValueExpr expr) {
        if (auto is_let_rec = std::get_if<const LetRecValue*>(&expr)) {
            auto let_rec = *is_let_rec;
            record_letrec(dst, let_rec);
            return extract_type(let_rec->body_expr());
        }
        if (auto is_seq = std::get_if<const Seq*>(&expr)) {
            assert(false);
        }
        return instantiate_var(std::get<const ValueVar*>(expr)->type());
    }
};

const TypeVar* extract_value_app_type(LetRecBuilder& builder, const CtorVar* ctor_var, const ArrayRef<const Var*>& args) {
    Node::FVSet set;
    set.insert(ctor_var);
    for (auto arg : args)
        set.insert(arg);
    const Scope* dst_scope = builder.vars_scope(set);
    Builder* dst = builder.find_suitable_builder(dst_scope, NodeKind::Type);

    auto [chain, ctor, inner_scope] = match_ctor_chain<ValueCtor>(builder.scope, ctor_var);
    assert(ctor && "ValueApp must be used on a known ctor");
    TypeExtractor extractor(*dst->as<LetRecBuilder>(), inner_scope, artic::as<const Value*>(ctor->body()));
    // size_t j = 0, k = 0;
    // for (size_t i = 0; i < args.size(); i++) {
    //     if (k >= chain[j]->params.size()) {
    //         j++;
    //         k = 0;
    //     }
    //     extractor.frame().insert(chain[j]->params[k++], args[i]);
    // }
    return extractor.with_chain_args<const TypeVar*>(*dst, chain, args, [&]() -> const TypeVar* {
        return extractor.extract_type(ctor->body_expr());
    });
}

ValueApp::ValueApp(Builder& builder, const CtorVar* ctor_var, const ArrayRef<const Var*>& args)
    : Node(builder.arena), App(builder, ctor_var, args), ValueDef(builder.arena, [&]() -> const TypeVar* {
        return extract_value_app_type(builder.enclosing_let_rec(), ctor_var, args);
        // TypeExtractor replacer(builder.enclosing_let_rec(), ctor->scope, ctor->body()->as<Value>());
        // for (size_t i = 0; i < args.size(); i++) {
        //     replacer.insert(ctor->params[i], args[i]);
        // }
        // return builder.enclosing_let_rec().maybe_schedule_type(replacer.instantiate<Node, Type>(ctor->body(), false));
    }()) {
}

void ValueApp::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    App::free_variables(vars, seen);
}

bool ValueApp::equals(const Def* other) const {
    if (auto other_vapp = other->isa<ValueApp>())
        return App::equals(other_vapp);
    return false;
}

ValueCtor::ValueCtor(Builder& builder, NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, ValueExpr body)
    : Node(builder.arena), Constructor(builder.enclosing_let_rec(), loc, scope, false, params, as_value(body))
{}

const Value* as_value(const ValueExpr& expr) {
    if (auto seq = std::get_if<const Seq*>(&expr)) {
        return *seq;
    }
    if (auto letrec = std::get_if<const LetRecValue*>(&expr)) {
        return *letrec;
    }
    return std::get<const ValueVar*>(expr);
}

ValueExpr as_valueexpr(const Value* value) {
    assert(value);
    if (auto seq = artic::isa<const Seq*>(value))
        return seq;
    if (auto letrec = artic::isa<const LetRecValue*>(value))
        return letrec;
    return artic::as<const ValueVar*>(value);
}

LetRecValue::LetRecValue(Builder& builder, Scope& scope, const ArrayRef<std::tuple<const Var*, const Node*>>& vars, ValueExpr expr)
    // TODO: make the type opaque if it leaks ?
    : Node(builder.arena), Value(builder.arena, as_value(expr)->type()), LetRec(builder, scope, vars, as_value(expr))
{}

struct SigRewriter : Rewriter {
    Builder& dst;
    ReverseIncompleteVars& reverse_vars;

    const Scope* s = nullptr;
    std::unique_ptr<FrameGuard> root_frame;

    SigRewriter(Builder& dst, ReverseIncompleteVars& reverse_vars) : Rewriter(dst.arena, dst.arena), dst(dst), reverse_vars(reverse_vars) {}

    const Var* lookup(const Var* var) const override {
        assert(root_frame);
        if (!var->binder->is_child_of(s) && s != var->binder)
            return var;
        return Rewriter::lookup(var);
    }

    const Node* rewrite(Builder& b, const Def* old) override {
        assert((!old->isa<TypeDef>() || old->isa<PrimDef>()));
        return old->rewrite(*this, b);
    }

    // enters let-recs recursively until a module is found, then rewrites the member definition and all the intermediate definitions as necessary
    const SigVar* extract_sig(const Scope& scope, SigExpr expr, const Key* key) {
        if (auto is_let_rec = std::get_if<const LetRecSig*>(&expr)) {
            auto let_rec = *is_let_rec;
            record_letrec(dst, let_rec);
            return extract_sig(let_rec->scope, let_rec->body_expr(), key);
        }
        auto sig = std::get<const SigVar*>(expr);
        if (auto incomplete_sig = match_sig_var<IncompleteSignature>(scope, sig)) {
            auto ctor = match_ctor_var<SignatureConstructor>(scope, incomplete_sig->ctor);
            if (!root_frame) {
                root_frame = std::make_unique<FrameGuard>(*this, dst);
                s = &ctor->scope;
            }
            for (auto& param : ctor->params) {
                for (auto& [type_var, access] : reverse_vars.type_access) {
                    if (type_var == param) {
                        frame().insert(param, access);
                    }
                }
            }
            return extract_sig(ctor->scope, ctor->body_expr(), key);
        }
        if (auto sig_module = match_sig_var<ModSignature>(*sig->binder, sig)) {
            auto found = sig_module->lookup(key);
            assert(found);
            return instantiate_var(found);
        }
        if (auto sig_app = match_sig_var<SigApp>(*sig->binder, sig)) {
            assert(sig_app->applied());
            return extract_sig(scope, sig_app->applied()->as<SigVar>(), key);
        }
        assert(false);
    }
};

const TypeVar* extract_mod_value_type(Builder& builder, const ModVar* mod, const Key* key) {
    ReverseIncompleteVars reverse_vars(builder);
    reverse_vars.visit(builder.scope, mod, mod->signature());
    SigRewriter sig_rewriter(builder, reverse_vars);
    auto sig = sig_rewriter.extract_sig(builder.scope, mod->signature(), key);
    if (auto value_sig = match_sig_var<ValueSignature>(builder.scope, sig)) {
        assert(value_sig->value_type);
        assert(builder.scope.is_in_scope(value_sig->value_type));
        return value_sig->value_type;
    }
    assert(false);
}

ModValueAccess::ModValueAccess(Builder& builder, const ModVar* mod, const Key* key) : ModAccess(builder, mod, key), Node(builder.arena), ValueDef(builder.arena, [&]() -> const TypeVar* {
    auto [member, member_s] = lookup_module_member(builder.scope, mod->signature(), key);
    assert(member);
    if (auto value_sig = match_sig_var<ValueSignature>(*member->binder, member)) {
        // easy case: the value has a type present in the signature and accessible from the outside
        if (value_sig->value_type && builder.scope.is_in_scope(value_sig->value_type)) {
            return value_sig->value_type;
        }
    }

    // hard case: we must rewrite the signature lazily and replace the floating type variables with their publicly
    // accessible equivalents exported through the signature, and accessing them through the same module path
    return extract_mod_value_type(builder, mod, key);
}()) {

}

bool ModValueAccess::equals(const Def* other) const {
    if (auto mva = other->isa<ModValueAccess>()) {
        return ModAccess::equals(mva);
    }
    return false;
}

void ModValueAccess::free_variables(FVSet& vars, Seen& seen) const {
    ModAccess::free_variables(vars, seen);
}

void LetRecValue::free_variables(FVSet& vars, Seen& seen) const {
    LetRec::free_variables(vars, seen);
    // type()->free_variables(vars, seen);
}

bool LetRecValue::equals(const Node* other) const {
    if (auto other_lrv = artic::isa<const LetRecValue*>(other)) {
        return LetRec::equals(other_lrv);
    }
    return false;
}

Call::Call(Builder& builder, NominalLoc loc, const ValueVar* callee, const ValueVar* arg) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    return match_type_var<tir::FnType>(builder.scope, callee->type())->codom;
}()), Node(builder.arena), NominalDef(loc), callee(callee), arg(arg) {}

/*size_t Call::hash() const {
    return fnv::Hash().combine(callee).combine(arg);
}

bool Call::equals(const Node* other) const {
    if (auto other_app = other->isa<Call>())
        return other_app->callee == callee && other_app->arg == arg;
    return false;
}*/

ImplicitCast::ImplicitCast(Builder& builder, NominalLoc loc, const ValueVar* src, const TypeVar* dst) : ValueDef(builder.arena, dst), Node(builder.arena), NominalDef(loc), src(src), dst(dst) {
    assert(is_subtype(src->type(), dst));
}

/*size_t ImplicitCast::hash() const {
    return fnv::Hash().combine(src).combine(dst);
}

bool ImplicitCast::equals(const Node* other) const {
    if (auto other_implicit_cast = other->isa<ImplicitCast>())
        return other_implicit_cast->src == src && other_implicit_cast->dst == dst;
    return false;
}*/

Cast::Cast(Arena& arena, NominalLoc loc, const ValueVar* src, const TypeVar* dst) : ValueDef(arena, dst), Node(arena), NominalDef(loc), src(src), dst(dst) {}

/*size_t Cast::hash() const {
    return fnv::Hash().combine(src).combine(dst);
}

bool Cast::equals(const Node* other) const {
    if (auto other_cast = other->isa<Cast>())
        return other_cast->src == src && other_cast->dst == dst;
    return false;
}*/

TypedLiteral::TypedLiteral(Builder& builder, Literal lit, const TypeVar* type) : ValueDef(builder.arena, type), Node(builder.arena), value(lit) {
    if (auto sized_array_type = match_type_var<SizedArrayType>(builder.scope, type)) {
        assert(match_type_var<PrimType>(builder.scope, sized_array_type->elem));
    }
}

size_t TypedLiteral::hash() const {
    auto h = fnv::Hash().combine(type());
    switch (value.tag) {
        case Literal::Char:
            h = h.combine(value.char_);
            break;
        case Literal::String:
            h = h.combine(value.string);
            break;
        case Literal::Double:
            h = h.combine(value.double_);
            break;
        case Literal::Integer:
            h = h.combine(value.integer);
            break;
        case Literal::Bool:
            h = h.combine(value.bool_);
            break;
    }
    return h;
}

bool TypedLiteral::equals(const Def* other) const {
    if (auto other_typed_literal = other->isa<TypedLiteral>()) {
        if (other_typed_literal->type() == type() && other_typed_literal->value.tag == value.tag) {
            switch (other_typed_literal->value.tag) {
                case Literal::Char: return other_typed_literal->value.char_ == value.char_;
                case Literal::String: return other_typed_literal->value.string == value.string;
                case Literal::Double: return other_typed_literal->value.double_ == value.double_;
                case Literal::Integer: return other_typed_literal->value.integer == value.integer;
                case Literal::Bool: return other_typed_literal->value.bool_ == value.bool_;
            }
        }
    }
    return false;
}

Undef::Undef(Arena& arena, const TypeVar* type) : ValueDef(arena, type), Node(arena) {}

size_t Undef::hash() const {
    return fnv::Hash().combine(type());
}

bool Undef::equals(const Def* other) const {
    if (auto other_undef = other->isa<Undef>()) {
        if (is_subtype(other_undef->type(), type()))
            return true;
    }
    return false;
}

Agg::Agg(Builder& builder, NominalLoc loc, const TypeVar* agg_type, const ArrayRef<const ValueVar*>& args) : ValueDef(builder.arena, agg_type), Node(builder.arena), NominalDef(loc), args(args) {
    auto& s = builder.scope;
    for (size_t i = 0; i < args.size(); i++) {
        auto mem_ty = member_type(builder.enclosing_let_rec(), agg_type, i);
        assert(is_subtype(args[i]->type(), mem_ty));
    }
}

size_t Agg::hash() const {
    auto h = fnv::Hash().combine(type());
    for (auto e : args)
        h = h.combine(e);
    return h;
}

bool Agg::equals(const Def* other) const {
    if (auto other_tuple = other->isa<Agg>()) {
        if (other_tuple->args.size() != args.size() || other_tuple->type() != type())
            return false;
        for (size_t i = 0; i < args.size(); i++) {
            if (other_tuple->args[i] != args[i])
                return false;
        }
        return true;
    }
    return false;
}

Extract::Extract(Builder& builder, NominalLoc loc, const ValueVar* src, const ValueVar* idx) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    auto& s = builder.scope;
    std::optional<size_t> known_idx;
    if (auto lit_idx = match_value_var<TypedLiteral>(s, idx))
        known_idx = lit_idx->value.as_integer();
    return member_type(builder.enclosing_let_rec(), src->type(), known_idx);
}()), Node(builder.arena), NominalDef(loc), src(src), idx(idx) {}

/*size_t Extract::hash() const {
    return fnv::Hash().combine(src).combine(idx);
}

bool Extract::equals(const Node* other) const {
    if (auto other_extract = other->isa<Extract>()) {
        if (other_extract->src == src && other_extract->idx == idx)
            return true;
    }
    return false;
}*/

Insert::Insert(Builder& builder, NominalLoc loc, const ValueVar* src, const ValueVar* idx, const ValueVar* elem) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    auto& s = builder.scope;
    std::optional<size_t> known_idx;
    if (auto lit_idx = match_value_var<TypedLiteral>(s, idx))
        known_idx = lit_idx->value.as_integer();
    auto member_ty = member_type(builder.enclosing_let_rec(), src->type(), known_idx);
    assert(is_subtype(elem->type(), member_ty));
    return src->type();
}()), Node(builder.arena), NominalDef(loc), src(src), idx(idx), elem(elem) {}

Variant::Variant(Builder& builder, NominalLoc loc, const TypeVar* type, size_t idx, const ValueVar* elem)
    : Node(builder.arena), ValueDef(builder.arena, type), NominalDef(loc), index(idx), elem(elem) {}

/*size_t Variant::hash() const {
    return fnv::Hash().combine(elem).combine(index).combine(type());
}

bool Variant::equals(const Def* other) const {
    if (auto other_variant = other->isa<Variant>()) {
        if (is_subtype(other_variant->type(), type()) && other_variant->elem == elem && other_variant->index == index)
            return true;
    }
    return false;
}*/

VariantIndex::VariantIndex(Builder& builder, NominalLoc loc, const ValueVar* src)
    : Node(builder.arena), ValueDef(builder.arena, builder.enclosing_let_rec().prim_type(ast::PrimType::U64)), NominalDef(loc), src(src) {}

/*size_t VariantIndex::hash() const {
    return fnv::Hash().combine(src);
}

bool VariantIndex::equals(const Node* other) const {
    if (auto other_variant = other->isa<VariantIndex>()) {
        return other_variant->src == src;
    }
    return false;
}*/

VariantExtract::VariantExtract(Builder& builder, NominalLoc loc, const ValueVar* src, size_t idx) : Node(builder.arena), ValueDef(builder.arena, [&]() -> const TypeVar* {
    return member_type(builder.enclosing_let_rec(), src->type(), idx);
}()), NominalDef(loc), src(src), index(idx) {}

/*size_t VariantExtract::hash() const {
    return fnv::Hash().combine(src).combine(index);
}

bool VariantExtract::equals(const Node* other) const {
    if (auto other_variant = other->isa<VariantExtract>()) {
        return other_variant->src == src && other_variant->index == index;
    }
    return false;
}*/

Repeat::Repeat(Builder& builder, NominalLoc loc, const TypeVar* type, const ValueVar* elem) : ValueDef(builder.arena, type), Node(builder.arena), NominalDef(loc), elem(elem) {
    auto is_array_type = match_type_var<ArrayType>(builder.scope, type);
    assert(is_array_type);
}

/*size_t Repeat::hash() const {
    return fnv::Hash().combine(type()).combine(elem);
}

bool Repeat::equals(const Def* other) const {
    if (auto other_rep = other->isa<Repeat>()) {
        if (is_subtype(other_rep->type(), type()) && other_rep->elem == elem)
            return true;
    }
    return false;
}*/

Proj::Proj(Builder& builder, NominalLoc loc, const ValueVar* src, const ValueVar* idx) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    auto& s = builder.scope;
    const TypeVar* pointee_t = nullptr;
    bool mut;
    size_t as;

    auto [ref_t, ref_pointee] = remove_ref(builder.scope, src->type());
    if (ref_t) {
        pointee_t = ref_t->pointee;
        mut = ref_t->is_mut;
        as = ref_t->addr_space;
    } else {
        auto [ptr_t, ptr_pointee] = remove_ptr(builder.scope, src->type());
        assert(ptr_t && "Proj works on Ref or Ptr types.");
        pointee_t = ptr_t->pointee;
        mut = ptr_t->is_mut;
        as = ptr_t->addr_space;
    }

    std::optional<size_t> known_idx;
    if (auto lit_idx = match_value_var<TypedLiteral>(s, idx))
        known_idx = lit_idx->value.as_integer();
    return builder.enclosing_let_rec().ref_type(member_type(builder.enclosing_let_rec(), pointee_t, known_idx), mut, as);
}()), Node(builder.arena), NominalDef(loc), src(src), idx(idx) {}

/*size_t Proj::hash() const {
    return fnv::Hash().combine(src).combine(idx);
}

bool Proj::equals(const Node* other) const {
    if (auto other_proj = other->isa<Proj>()) {
        if (other_proj->src == src && other_proj->idx == idx)
            return true;
    }
    return false;
}*/

/*Bind::Bind(Builder& builder, const ValueVar* param, const Value* value) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    if (!value->type()->subtype(builder.scope, param->type())) {
        assert(false);
    }
    return builder.enclosing_let_rec().tuple_type({});
}()), Node(builder.arena), param(param), value(value) {}

size_t Bind::hash() const {
    return fnv::Hash().combine(param).combine(value);
}

bool Bind::equals(const Node* other) const {
    if (auto other_bind = other->isa<Bind>()) {
        if (other_bind->param == param && other_bind->value == value)
            return true;
    }
    return false;
}*/

Seq::Seq(Builder& builder, NominalLoc loc, const ArrayRef<Bind>& evaluate, ValueExpr expr) : ValueDef(builder.arena, as_value(expr)->type()), Node(builder.arena), NominalDef(loc), evaluate(evaluate), yield(expr) {
    assert(!evaluate.empty());
    for (auto e : evaluate) {
        // if (auto bind = std::get_if<Bind>(&e)) {
        //
        // }
        // assert(!e->is_var());
    }
}

/*size_t Seq::hash() const {
    auto h = fnv::Hash().combine(as_value(yield));
    for (auto e : evaluate) {
        if (auto bind = std::get_if<Bind>(&e)) {
            h = h.combine(bind->var);
            h = h.combine(bind->value);
        } else {
            h = h.combine(std::get<const ValueDef*>(e));
        }
    }
    return h;
}

bool Seq::equals(const Node* other) const {
    if (auto other_seq = other->isa<Seq>()) {
        if (other_seq->yield != yield)
            return false;
        if (other_seq->evaluate.size() != evaluate.size())
            return false;
        for (size_t i = 0; i < evaluate.size(); i++) {
            if (other_seq->evaluate[i].index() != evaluate[i].index())
                return false;
            if (auto bind = std::get_if<Bind>(&evaluate[i])) {
                auto other_bind = std::get<Bind>(other_seq->evaluate[i]);
                if (bind->var != other_bind.var)
                    return false;
                if (bind->value != other_bind.value)
                    return false;
            } else {
                auto def = std::get<const ValueDef*>(evaluate[i]);
                auto other_def = std::get<const ValueDef*>(other_seq->evaluate[i]);
                if (!def->equals(other_def))
                    return false;
            }
        }
        return true;
    }
    return false;
}*/

using namespace artic::ast;

UnOp::UnOp(Builder& builder, NominalLoc loc, const UnaryExpr::Tag tag, const ValueVar* arg) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    auto [ref_type, arg_type] = remove_ref(builder.scope, arg->type());
    if (tag == UnaryExpr::Known)
        return builder.enclosing_let_rec().bool_type();
    if (tag == UnaryExpr::Forget)
        return arg->type();
    if (tag == UnaryExpr::AddrOf)
        return builder.enclosing_let_rec().ptr_type(arg_type, false, ref_type ? ref_type->addr_space : 0);
    if (tag == UnaryExpr::AddrOfMut)
        return builder.enclosing_let_rec().ptr_type(arg_type, true, ref_type->addr_space);
    if (tag == UnaryExpr::Deref) {
        if (auto ptr_type = match_type_var<PtrType>(builder.scope, arg_type))
            return builder.enclosing_let_rec().ref_type(ptr_type->pointee, ptr_type->is_mut, ptr_type->addr_space);
        return builder.enclosing_let_rec().type_error();
    }
    return arg_type;
}()), Node(builder.arena), NominalDef(loc), tag(tag), arg(arg) {}

/*size_t UnOp::hash() const {
    return fnv::Hash().combine(tag).combine(arg);
}

bool UnOp::equals(const Node* other) const {
    if (auto other_unop = other->isa<UnOp>()) {
        if (other_unop->arg == arg && other_unop->tag == tag)
            return true;
    }
    return false;
}*/

BinOp::BinOp(Builder& builder, NominalLoc loc, const BinaryExpr::Tag tag, const ValueVar* lhs, const ValueVar* rhs) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    if (BinaryExpr::has_eq(tag)) {
        assert(match_type_var<RefType>(builder.scope, lhs->type()));
        return builder.enclosing_let_rec().unit_type();
    } if (BinaryExpr::has_cmp(tag))
        return builder.enclosing_let_rec().bool_type();
    if (lhs->type() != rhs->type())
        return builder.enclosing_let_rec().type_error();
    return lhs->type();
}()), Node(builder.arena), NominalDef(loc), tag(tag), lhs(lhs), rhs(rhs) {}

/*size_t BinOp::hash() const {
    return fnv::Hash().combine(tag).combine(lhs).combine(rhs);
}

bool BinOp::equals(const Node* other) const {
    if (auto other_binop = other->isa<BinOp>()) {
        if (other_binop->tag == tag && other_binop->lhs == lhs && other_binop->rhs == rhs)
            return true;
    }
    return false;
}*/

MemOp::MemOp(Builder& builder, NominalLoc loc, Tag tag, const ValueVar* ptr, const ArrayRef<const ValueVar*>& ops) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    if (auto addr_type = match_type_var<AddrType>(builder.scope, ptr->type())) {
        switch (tag) {
            case Tag::Load: return addr_type->pointee;
            case Tag::Store: {
                assert(ops.size() == 1);
                assert(is_subtype(ops[0]->type(), addr_type->pointee));
                return builder.unit_type();
            }
        }
        assert(false);
    }
    return builder.type_error();
}()), Node(builder.arena), NominalDef(loc), tag(tag), ptr(ptr), ops(ops) {}

void MemOp::free_variables(FVSet& set, Seen& seen) const {
    ptr->free_variables(set, seen);
    for (auto op : ops)
        op->free_variables(set, seen);
}

Builtin::Builtin(Builder& builder, NominalLoc loc, Tag tag, const ArrayRef<const Var*>& args) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    switch (tag) {
        case Tag::AlignOf:
        case Tag::SizeOf:
            return builder.enclosing_let_rec().prim_type(ast::PrimType::I64);
        case Tag::BitCast:
            return args[0]->as<TypeVar>();
        case Tag::Insert:
            return args[0]->as<ValueVar>()->type();
        case Tag::Select:
            return args[1]->as<ValueVar>()->type();
        case Tag::SignBit:
        case Tag::IsNaN:
        case Tag::IsFinite:
            return builder.enclosing_let_rec().bool_type();
        case Tag::Compare: {
            auto t = args[0]->as<TypeVar>();
            return builder.fn_type(builder.tuple_type(Array { builder.ptr_type(t, false, 0), builder.ptr_type(t, false, 0) }), builder.bool_type());
        }
    }
    assert(false && "unhandled builtin");
    return nullptr;
}()), Node(builder.arena), NominalDef(loc), tag(tag), args(args) {}

/*size_t Builtin::hash() const {
    auto h = fnv::Hash();
    h = h.combine(tag);
    for (auto arg : args)
        h = h.combine(arg->hash());
    return h;
}

bool Builtin::equals(const Node* other) const {
    if (auto other_builtin = other->isa<Builtin>()) {
        if (other_builtin->tag != tag)
            return false;
        if (other_builtin->args.size() != args.size())
            return false;
        for (size_t i = 0; i < args.size(); i++) {
            if (other_builtin->args[i] != args[i])
                return false;
        }
        return true;
    }
    return false;
}*/

MathOp::MathOp(Builder& builder, NominalLoc loc, thorin::MathOpTag tag, const ArrayRef<const ValueVar*>& args)
: ValueDef(builder.arena, args[0]->type()), Node(builder.arena), NominalDef(loc), tag(tag), args(args) {}

/*size_t MathOp::hash() const {
    auto h = fnv::Hash();
    h = h.combine(tag);
    for (auto arg : args)
        h = h.combine(arg->hash());
    return h;
}

bool MathOp::equals(const Node* other) const {
    if (auto other_mathop = other->isa<MathOp>()) {
        if (other_mathop->tag != tag)
            return false;
        if (other_mathop->args.size() != args.size())
            return false;
        for (size_t i = 0; i < args.size(); i++) {
            if (other_mathop->args[i] != args[i])
                return false;
        }
        return true;
    }
    return false;
}*/

Asm::Asm(Builder& builder, NominalLoc loc, std::string src, const ArrayRef<Constr>& ins, const ArrayRef<Constr>& outs, const ArrayRef<std::string>& clobs, const ArrayRef<std::string>& opts)
    : ValueDef(builder.arena, builder.unit_type()), Node(builder.arena), NominalDef(loc), src(src), ins(ins), outs(outs), clobs(clobs), opts(opts) {}

void Asm::free_variables(FVSet& set, Seen& seen) const {
    for (auto constraint : ins) {
        constraint.expr->free_variables(set, seen);
    }
    for (auto constraint : outs) {
        constraint.expr->free_variables(set, seen);
    }
}

Block::Block(Builder& builder, NominalLoc loc, ValueExpr expr) : ValueDef(builder.arena, [&]() -> const tir::TypeVar* {
    return as_value(expr)->type();
}()), Node(builder.arena), NominalDef(loc), expr(expr) {}

Branch::Branch(Builder& builder, NominalLoc loc, const ValueVar* cond, const Function* true_branch, const Function* else_branch) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    if (!is_bool_type(cond->type()))
        return builder.enclosing_let_rec().type_error();
    // both branches must have no param
    if (!is_unit_type(true_branch->param->type()))
        return builder.enclosing_let_rec().type_error();
    if (!is_unit_type(else_branch->param->type()))
        return builder.enclosing_let_rec().type_error();
    // both branches must yield the same thing (if we do direct-style which we don't ATP!)
    if (true_branch->resolve_type(builder.scope)->codom != else_branch->resolve_type(builder.scope)->codom)
        return builder.enclosing_let_rec().type_error();
    return true_branch->resolve_type(builder.scope)->codom;
}()), Node(builder.arena), NominalDef(loc), cond(cond), true_branch(true_branch), else_branch(else_branch) {
}

/*size_t Branch::hash() const {
    return fnv::Hash().combine(cond).combine(true_branch).combine(else_branch);
}

bool Branch::equals(const Node* other) const {
    if (auto other_branch = other->isa<Branch>()) {
        if (other_branch->cond == cond && other_branch->true_branch == true_branch && other_branch->else_branch == else_branch)
            return true;
    }
    return false;
}*/

Match::Match(Builder& builder, NominalLoc loc, const ValueVar* value, Array<Case>&& cases)
: Node(builder.arena), ValueDef(builder.arena, builder.enclosing_let_rec().no_ret_type()), NominalDef(loc), value(value), cases(std::move(cases)) {
    for (auto& cas : this->cases) {
    }
}

Switch::Switch(Builder& builder, NominalLoc loc, const ValueVar* value, const Function* default_case, Array<Case>&& cases)
    : Node(builder.arena), ValueDef(builder.arena, builder.enclosing_let_rec().no_ret_type()), NominalDef(loc), value(value), default_case(default_case), cases(std::move(cases))
{}

Control::Control(Builder& builder, NominalLoc loc, const Function* fn) : ValueDef(builder.arena, [&]() -> const TypeVar* {
    if (!match_type_var<NoRetType>(builder.scope, fn->codom))
        return builder.enclosing_let_rec().type_error();
    if (auto yield_fn_type = match_type_var<tir::FnType>(builder.scope, fn->param->type())) {
        if (!match_type_var<NoRetType>(builder.scope, yield_fn_type->codom))
            return builder.enclosing_let_rec().type_error();
        return yield_fn_type->dom;
    }
    return builder.enclosing_let_rec().type_error();
}()), NominalDef(loc), Node(builder.arena), body(fn) {}

/*size_t Control::hash() const {
    return fnv::Hash().combine(body);
}

bool Control::equals(const Node* other) const {
    if (auto other_control = other->isa<Control>()) {
        if (other_control->body == body)
            return true;
    }
    return false;
}*/

// Free variables ------------------------------------------------------------------

void Unit::free_variables(FVSet&, Seen&) const {}

void ErrorValue::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
}

void Undef::free_variables(FVSet& vars, Seen& seen) const {
    return type()->free_variables(vars, seen);
}

void TypedLiteral::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
}

void ValueVar::free_variables(FVSet& vars, Seen& seen) const {
    Var::free_variables(vars, seen);
    type()->free_variables(vars, seen);
}

void Function::free_variables(FVSet& vars, Seen& seen) const {
    // TODO: track params
    type()->free_variables(vars, seen);
    FVSet rhs;
    if (body_)
        as_value(*body_)->free_variables(rhs, seen);
    rhs.erase(param);
    vars.merge(rhs);
    param->type()->free_variables(vars, seen);
}

void Call::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    callee->free_variables(vars, seen);
    arg->free_variables(vars, seen);
}

void GlobalVariable::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    if (init)
        as_value(*init)->free_variables(vars, seen);
}

void LocalVariable::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
}

void Agg::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    for (auto arg : args)
        arg->free_variables(vars, seen);
}

void Repeat::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    elem->free_variables(vars, seen);
}

void Extract::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    src->free_variables(vars, seen);
    idx->free_variables(vars, seen);
}

void Insert::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    src->free_variables(vars, seen);
    idx->free_variables(vars, seen);
    elem->free_variables(vars, seen);
}

void Variant::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    elem->free_variables(vars, seen);
}

void VariantIndex::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    src->free_variables(vars, seen);
}

void VariantExtract::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    src->free_variables(vars, seen);
}

void Proj::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    src->free_variables(vars, seen);
    idx->free_variables(vars, seen);
}

void Seq::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    FVSet rhs;
    as_value(yield)->free_variables(rhs, seen);
    for (size_t i = evaluate.size() - 1; i < evaluate.size(); i--) {
        auto bind = evaluate[i];
        bind.value->free_variables(rhs, seen);
        rhs.erase(bind.var);
        bind.value->type()->free_variables(rhs, seen);
        bind.var->type()->free_variables(rhs, seen);
    }
    vars.merge(rhs);
}

void Cast::free_variables(FVSet& vars, Seen& seen) const {
    dst->free_variables(vars, seen);
    src->free_variables(vars, seen);
}

void ImplicitCast::free_variables(FVSet& vars, Seen& seen) const {
    dst->free_variables(vars, seen);
    src->free_variables(vars, seen);
}

void UnOp::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    arg->free_variables(vars, seen);
}

void BinOp::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    lhs->free_variables(vars, seen);
    rhs->free_variables(vars, seen);
}

void Builtin::free_variables(FVSet& vars, Seen& seen) const {
    for (auto arg : args)
        arg->free_variables(vars, seen);
}

void MathOp::free_variables(FVSet& vars, Seen& seen) const {
    for (auto arg : args)
        arg->free_variables(vars, seen);
}

void Block::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    as_value(expr)->free_variables(vars, seen);
}

void Branch::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    cond->free_variables(vars, seen);
    true_branch->free_variables(vars, seen);
    else_branch->free_variables(vars, seen);
}

void Match::Ptrn::free_variables(FVSet& vars, Seen& seen) const {
    type->free_variables(vars, seen);
    if (elem_ptrns) {
        for (auto& [_, sub] : *elem_ptrns)
            sub->free_variables(vars, seen);
    }
    if (sub_ptrn)
        sub_ptrn->free_variables(vars, seen);
}

void Match::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    value->free_variables(vars, seen);
    for (auto& cas : cases) {
        cas.ptrn->free_variables(vars, seen);
        cas.branch->free_variables(vars, seen);
    }
}

void Switch::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    value->free_variables(vars, seen);
    for (auto& cas : cases) {
        auto& [value, fn] = cas;
        value->free_variables(vars, seen);
        fn->free_variables(vars, seen);
    }
    default_case->free_variables(vars, seen);
}

void Control::free_variables(FVSet& vars, Seen& seen) const {
    type()->free_variables(vars, seen);
    body->free_variables(vars, seen);
}

}

}
