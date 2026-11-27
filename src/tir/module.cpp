#include "artic/tir/module.h"

#include "artic/check.h"
#include "artic/tir/builder.h"
#include "artic/tir/scope.h"
#include "artic/tir/rewrite.h"
#include "artic/tir/inspect.h"
#include "artic/tir/unify.h"

namespace artic::tir {

Module::Module(Builder& builder, std::unordered_map<const Key*, const Var*>&& decls, const SigVar* signature, const ast::ModDecl* decl)
    : ModDef(), NominalDef(), Node(builder.arena), decls(std::move(decls)), decl(decl), signature_(signature) {
    const ModSignature* ms = resolve_sig_var(builder.scope, signature->as<SigVar>())->isa<ModSignature>();
    assert(ms);
}

const Sig* as_sig(const SigExpr& expr) {
    if (auto letrec = std::get_if<const LetRecSig*>(&expr)) {
        return *letrec;
    }
    return std::get<const SigVar*>(expr);
}

SigExpr as_sigexpr(const Sig* sig) {
    assert(sig);
    if (auto letrec = artic::isa<const LetRecSig*>(sig))
        return letrec;
    return artic::as_dyn<const SigVar*>(sig);
}

const Mod* as_mod(const ModExpr& expr) {
    if (auto letrec = std::get_if<const LetRecMod*>(&expr)) {
        return *letrec;
    }
    return std::get<const ModVar*>(expr);
}

ModExpr as_modexpr(const Mod* value) {
    assert(value);
    if (auto letrec = artic::isa<const LetRecMod*>(value))
        return letrec;
    return artic::as_dyn<const ModVar*>(value);
}

const Var* Module::lookup(const Key* key) const {
    for (auto [decl_key, var] : decls) {
        if (decl_key == key)
            return var;
    }
    return nullptr;
}

size_t Key::hash() const {
    fnv::Hash h;
    for (auto c : name)
        h = h.combine(c);
    return h;
}

bool Key::equals(const Node* other) const {
    if (auto other_key = artic::isa<const Key*>(other)) {
        return other_key->name == name;
    }
    return false;
}

ValueSignature::ValueSignature(Builder& builder, const TypeVar* value_type) : Node(builder.arena), SigDef(), PrimDef(), value_type(value_type) {}

size_t ValueSignature::hash() const {
    return value_type->hash();
}

bool ValueSignature::equals(const Def* other) const {
    if (auto other_vs = other->isa<ValueSignature>()) {
        return other_vs->value_type == value_type;
    }
    return false;
}

TypeSignature::TypeSignature(Builder& builder, const TypeVar* type) : Node(builder.arena), SigDef(), PrimDef(), type(type) {}

size_t TypeSignature::hash() const {
    auto h = fnv::Hash();
    if (type)
        h = h.combine(type->hash());
    return h;
}

bool TypeSignature::equals(const Def* other) const {
    if (auto other_ts = other->isa<TypeSignature>()) {
        if (type)
            return other_ts->type == type;
    }
    return false;
}

ModSignature::ModSignature(Builder& builder, bool nominal, std::unordered_map<const Key*, const SigVar*>&& elems)
    : Node(builder.arena), SigDef(), PrimDef(), nominal(nominal), elems(std::move(elems))
{}

size_t ModSignature::hash() const {
    auto h = fnv::Hash();
    for (auto [key, val] : elems)
        h = h.combine(key->hash()).combine(val->hash());
    return h;
}

bool ModSignature::equals(const Def* other) const {
    if (auto other_ms = other->isa<ModSignature>()) {
        if (nominal != other_ms->nominal)
            return false;
        if (nominal)
            return this == other_ms;
        if (other_ms->elems.size() != elems.size())
            return false;
        return other_ms->elems == elems;
    }
    return false;
}

const SigVar* ModSignature::lookup(const Key* key) const {
    auto found = elems.find(key);
    if (found == elems.end())
        return nullptr;
    return found->second;
}

const Key* ModSignature::lookup_key(const ast::Identifier& id) const {
    for (auto [key, _] : elems) {
        if (key->name == id.name)
            return key;
    }
    return nullptr;
}

CtorSignature::CtorSignature(Builder& builder, const ArrayRef<NodeKind>& dom, std::variant<const SigVar*, NodeKind> codom) : Node(builder.arena), SigDef(), PrimDef(), dom(dom), codom(codom) {
    // assert(codom->is_simple());
}

int CtorSignature::depth(const Scope& scope) const {
    if (auto has_more = std::get_if<const SigVar*>(&codom)) {
        auto ctor_sig = match_sig_var<CtorSignature>(scope, *has_more);
        assert(ctor_sig);
        return 1 + ctor_sig->depth(scope);
    }
    return 1;
}

size_t CtorSignature::hash() const {
    auto h = fnv::Hash();
    for (auto d : dom)
        h = h.combine(d);
    if (auto kind = std::get_if<NodeKind>(&codom))
        h = h.combine(kind);
    else
        h = h.combine(std::get<const SigVar*>(codom)->hash());
    return h;
}

bool CtorSignature::equals(const Def* other) const {
    if (auto other_cts = other->isa<CtorSignature>()) {
        if (other_cts->dom.size() != dom.size())
            return false;
        for (size_t i = 0; i < other_cts->dom.size(); i++) {
            if (other_cts->dom[i] != dom[i])
                return false;
        }
        return codom == other_cts->codom;
    }
    return false;
}

SigVar::SigVar(Builder& builder, std::optional<ast::Identifier> id) : Node(builder.arena), Var(id), Sig() {}

bool SigVar::can_bind(UnifyState& us, const Node* other) const {
    if (artic::isa<const Sig*>(other))
        return true;
    return false;
}

IncompleteSignature::IncompleteSignature(Builder& builder, const CtorVar* var) : SigDef(), Node(builder.arena), ctor(var) {}

void IncompleteSignature::free_variables(FVSet& vars, Seen& seen) const {
    ctor->free_variables(vars, seen);
}

SigApp::SigApp(Builder& builder, const CtorVar* applicand, const ArrayRef<const Var*>& args) : App(builder, applicand, args), SigDef(), Node(builder.arena) {}

LetRecSig::LetRecSig(Builder& builder, Scope& scope, const ArrayRef<std::tuple<const Var*, const Node*>>& vars, SigExpr expr) : LetRec(builder, scope, vars, as_sig(expr)), Node(builder.arena), Sig() {}

bool LetRecSig::equals(const Node* other) const {
    if (auto other_lrt = artic::isa<const LetRecSig*>(other)) {
        return LetRec::equals(other_lrt);
    }
    return false;
}

void LetRecSig::free_variables(FVSet& vars, Seen& seen) const {
    LetRec::free_variables(vars, seen);
}

SignatureConstructor::SignatureConstructor(Builder& builder, Scope& scope, const ArrayRef<const Var*>& params, SigExpr expr) : Constructor(builder.enclosing_let_rec(), scope, true, params, as_sig(expr)), Node(builder.arena) {}

void SignatureConstructor::free_variables(FVSet& vars, Seen& seen) const {
    Constructor::free_variables(vars, seen);
}

SigError::SigError(Arena& arena) : Node(arena), SigDef(), PrimDef() {}

const SigVar* Sig::from_node(Builder& builder, const Var* node, bool public_interface) {
    switch (node->kind()) {
        case NodeKind::Value: {
            auto value = node->as<ValueVar>();
            return builder.value_signature(value->type());
        }
        case NodeKind::Type: {
            return builder.type_signature(public_interface ? node->as<TypeVar>() : nullptr);
        }
        case NodeKind::Module: {
            return node->as<ModVar>()->signature();
        }
        // Module constructors have no signature
        case NodeKind::Ctor: {
            return node->as<CtorVar>()->ctor_sig;
            // while (auto ctor_var = node->isa<CtorVar>()) {
            //     node = builder.scope.resolve_ctor(ctor_var);
            // }
            // const Constructor* ctor = node->as<Constructor>();
            // Array<const Sig*> dom(ctor->params.size());
            // for (size_t i = 0; i < dom.size(); i++)
            //     dom[i] = Sig::from_node(builder, ctor->params[i], false);
            // return builder.ctor_signature(dom, Sig::from_node(builder, ctor->body(), false));
        }
        case NodeKind::Signature: {
            return node->as<SigVar>();
        }
        default: assert(false);
    }
}

struct SigVisibilityRewriter : Rewriter {
    LetRecBuilder& dst;
    std::unique_ptr<LetRecBuilder> letrec;
    LetRecBuilder& innermost;
    FrameGuard root_frame;

    struct WrapFrame {
        const TypeVar* var;
        std::unique_ptr<LetRecBuilder> letrec;
        std::unique_ptr<AbstractBuilder> abs;
    };

    std::vector<WrapFrame> extra;

    SigVisibilityRewriter(LetRecBuilder& dst) : Rewriter(dst.arena, dst.arena), dst(dst), letrec(std::make_unique<LetRecBuilder>(dst, "sig_body_builder")), innermost(*letrec), root_frame(*this, innermost) {}

    const Var* lookup(const Var* var) const override {
        auto done =  Rewriter::lookup(var);
        if (done)
            return done;
        if (!lookup_pending(var))
            return var;
        return nullptr;
    }


    const Node* rewrite(Builder& b, const Def* old) override {
        // if (old->isa<TypeSignature>())
        //     return b.type_signature(nullptr);
        if (old->isa<StructType>()) {
            int i = extra.size();
            auto abs = std::make_unique<AbstractBuilder>(dst, "extra_abs_builder<" + std::to_string(i) + ">");
            auto type_var = abs->type_var(std::nullopt);
            abs->register_var(type_var);
            // this->letrec->reparent(*abs);
            extra.emplace_back(type_var, std::move(this->letrec), std::move(abs));
            this->letrec = std::make_unique<LetRecBuilder>(dst, "extra_outer_letrec_builder<" + std::to_string(i) + ">");
            if (extra.size() == 1)
                innermost.reparent(*extra.back().abs);
            else {
                extra[extra.size() - 2].abs->reparent(*extra[extra.size() - 1].letrec);
                extra[extra.size() - 1].letrec->reparent(*extra.back().abs);
            }
            return type_var;
        }

        assert((!old->isa<TypeDef>() || old->isa<PrimDef>()));
        return old->rewrite(*this, b);
    }

private:
    // enters let-recs recursively until a leaf is found, then rewrites the leaf and all the intermediate definitions as necessary
    const SigVar* extract_sig(ModExpr expr) {
        if (auto is_let_rec = std::get_if<const LetRecMod*>(&expr)) {
            auto let_rec = *is_let_rec;
            record_letrec(innermost, let_rec);
            return extract_sig(let_rec->body_expr());
        }
        return instantiate_var(std::get<const ModVar*>(expr)->signature());
    }

public:
    const SigVar* extract_sig_wrapped(ModExpr expr) {
        const SigVar* sig = extract_sig(expr);
        for (size_t j = 0; j < extra.size(); j++) {
            LetRecBuilder* parent_builder;
            if (j < extra.size() - 1) {
                parent_builder = &(*extra[j + 1].letrec);
            } else {
                parent_builder = &dst;
            }
            Array<const Var*> vars { extra[j].var };
            assert(&*extra[j].letrec != &dst);
            auto ctor = parent_builder->sig_ctor(extra[j].abs->scope, vars, extra[j].letrec->finish_signature(sig));
            sig = parent_builder->incomplete_sig(ctor);
        }
        // sig->dump_deep(3);
        return sig;
    }
};

const SigVar* Sig::import_sig(LetRecBuilder& dst, const ModCtor* ctor) {
    assert(false);
}

const SigVar* extract_mod_app_signature(LetRecBuilder& builder, const CtorVar* ctor_var, const ArrayRef<const Var*>& args) {
    Node::FVSet set;
    set.insert(ctor_var);
    for (auto arg : args)
        set.insert(arg);
    const Scope* dst_scope = builder.vars_scope(set);
    Builder* dst = builder.find_suitable_builder(dst_scope, NodeKind::Type);

    SigVisibilityRewriter extractor(*dst->as<LetRecBuilder>());
    auto [chain, ctor, ctor_scope] = match_ctor_chain<ModCtor>(builder.scope, ctor_var);
    return extractor.with_chain_args<const SigVar*>(builder, chain, args, [&]() -> const SigVar* {
        return extractor.extract_sig_wrapped(ctor->body_expr());
    });
}

/*const Node* Sig::to_error(Builder& builder) const {
    switch (elem_kind) {
        case NodeKind::Value: {
            return builder.error_value(value_type);
        }
        case NodeKind::Type: {
            return builder.type_error();
        }
        case NodeKind::Module: {
            return builder.mod_error();
        }
        default: assert(false);
    }
}*/

const SigVar* Module::signature() const {
    return signature_;
}

ModVar::ModVar(Builder& builder, std::optional<ast::Identifier> id, const SigVar* signature)
    : Node(builder.arena), Var(id), signature_(signature) {}

const SigVar* ModVar::signature() const {
    assert(signature_);
    return signature_;
}

bool ModVar::can_bind(UnifyState& us, const Node* other) const {
    if (auto mod = artic::isa<const Mod*>(other)) {
        return unify_signatures(mod->signature(), signature(), &us);
    }
    return false;
}

const SigVar* ModModAccess::signature() const {
    return signature_;
}

ModAccess::ModAccess(Builder& builder, const ModVar* mod, const Key* key)
    : PrimDef(), mod(mod), key(key) {
    assert(mod->kind() == NodeKind::Module);
}

ModModAccess::ModModAccess(Builder& builder, const ModVar* mod, const Key* key)
    : Node(builder.arena), ModDef(), ModAccess(builder, mod, key), signature_([&]() -> const SigVar*  {
        auto mod_sig = resolve_sig_var(builder.scope, mod->signature()->as<SigVar>())->as<ModSignature>();
        return mod_sig->elems.find(key)->second;
    }()) {
    assert(mod->kind() == NodeKind::Module);
}

size_t ModAccess::hash() const {
    return fnv::Hash().combine(mod).combine(key);
}

bool ModAccess::equals(const Def* other) const {
    if (auto other_access = other->isa<ModAccess>()) {
        if (other_access->mod == mod && other_access->key == key)
            return true;
    }
    return false;
}

bool ModModAccess::equals(const Def* other) const {
    if (auto other_access = other->isa<ModModAccess>()) {
        return ModAccess::equals(other_access);
    }
    return false;
}

/*ModAccess::ModAccess(Arena& arena, const ModValue* mod, const Key* key) : ModAccess {
    assert(false && "TODO");
}*/

ModCtor::ModCtor(Builder& builder, Scope& scope, const ArrayRef<const Var*>& params, ModExpr expr)
    : Node(builder.arena), Constructor(builder.enclosing_let_rec(), scope, false, params, as_mod(expr)) {
    // assert(signature_->elem_kind == NodeKind::Ctor);
    // assert(signature->dom.size() == params.size());
    for (size_t i = 0; i < params.size(); i++) {
        // assert(signature->dom[i]->is_sub(builder.scope, params[i]->signature()));
    }
}

ModApp::ModApp(Builder& builder, const CtorVar* applicand, const ArrayRef<const Var*>& args)
    : ModDef()
    /*: ModValue([&]() -> NodeKind {
    auto ctor_sig = applicand->signature();
    assert(ctor_sig->elem_kind == NodeKind::Ctor);
    assert(ctor_sig->dom.size() == args.size());
    for (size_t i = 0; i < ctor_sig->dom.size(); i++) {
        assert(Signature::from_node(builder, args[i])->is_sub(builder.scope, ctor_sig->dom[i]));
    }
    signature_ = ctor_sig->codom;
    return signature_->elem_kind;
}())*/, Node(builder.arena), App(builder, applicand,args), signature_(extract_mod_app_signature(builder.enclosing_let_rec(), applicand, args)) {}

size_t ModApp::hash() const {
    auto h = fnv::Hash().combine(applicand_);
    for (auto arg : args)
        h = h.combine(arg);
    return h;
}

bool ModApp::equals(const Def* other) const {
    if (auto other_app = other->isa<ModApp>()) {
        if (args.size() != other_app->args.size())
            return false;
        for (size_t i = 0; i < args.size(); i++) {
            if (args[i] != other_app->args[i])
                return false;
        }
        return applicand_ == other_app->applicand_;
    }
    return false;
}

const SigVar* ModApp::signature() const {
    return signature_;
}

ModCast::ModCast(Builder& builder, const SigVar* dst, const ModVar* src)
    : ModDef(), Node(builder.arena), dst(dst), src(src) {}

size_t ModCast::hash() const {
    auto h = fnv::Hash().combine(dst);
    h = h.combine(src);
    return h;
}

bool ModCast::equals(const Def* def) const {
    if (auto other_cast = def->isa<ModCast>()) {
        return other_cast->dst == dst && other_cast->src == src;
    }
    return false;
}

void ModCast::free_variables(FVSet& vars, Seen& seen) const {
    src->free_variables(vars, seen);
    dst->free_variables(vars, seen);
}

const SigVar* ModCast::signature() const {
    return dst;
}

ModError::ModError(Builder& builder)
    : ModDef(), PrimDef(), Node(builder.arena), signature_(builder.enclosing_let_rec().sig_error()) {}

size_t ModError::hash() const {
    return fnv::Hash().combine(1337);
}

bool ModError::equals(const Def* other) const {
    if (other->isa<ModError>())
        return true;
    return false;
}

const SigVar* ModError::signature() const {
    return signature_;
}

LetRecMod::LetRecMod(Builder& builder, Scope& scope, const ArrayRef<std::tuple<const Var*, const Node*>>& vars, ModExpr expr)
    : Node(builder.arena), Mod(), LetRec(builder, scope, vars, as_mod(expr))
{}

bool LetRecMod::equals(const Node* other) const {
    if (auto other_lrm = artic::isa<const LetRecMod*>(other)) {
        return LetRec::equals(other_lrm);
    }
    return false;
}

// Free variables ------------------------------------------------------------------

void ValueSignature::free_variables(FVSet& vars, Seen& seen) const {
    value_type->free_variables(vars, seen);
}

void TypeSignature::free_variables(FVSet& vars, Seen& seen) const {
    if (type)
        type->free_variables(vars, seen);
}

void ModSignature::free_variables(FVSet& vars, Seen& seen) const {
    for (auto [_, val] : elems)
        val->free_variables(vars, seen);
}

void CtorSignature::free_variables(FVSet& vars, Seen& seen) const {
    // for (auto d : dom)
    //     d->free_variables(vars, seen);
    //codom->free_variables(vars, seen);
    if (auto codom_v = std::get_if<const SigVar*>(&codom))
        (*codom_v)->free_variables(vars, seen);
}

void ModVar::free_variables(FVSet& vars, Seen& seen) const {
    Var::free_variables(vars, seen);
    if (signature_)
        signature_->free_variables(vars, seen);
}

void ModAccess::free_variables(FVSet& vars, Seen& seen) const {
   mod->free_variables(vars, seen);
}

void ModModAccess::free_variables(FVSet& vars, Seen& seen) const {
   ModAccess::free_variables(vars, seen);
   signature_->free_variables(vars, seen);
}

void Module::free_variables(FVSet& vars, Seen& seen) const {
    for (auto  [var, def] : decls) {
        // free variables of the variable themselves matter
        var->free_variables(vars, seen);
        def->free_variables(vars, seen);
    }
    signature()->free_variables(vars, seen);
}

void LetRecMod::free_variables(FVSet& vars, Seen& seen) const {
    LetRec::free_variables(vars, seen);
    // signature()->free_variables(vars, seen);
}

void ModCtor::free_variables(FVSet& vars, Seen& seen) const {
    return Constructor::free_variables(vars, seen);
}

void ModApp::free_variables(FVSet& vars, Seen& seen) const {
    applicand()->free_variables(vars, seen);
    for (auto arg : args)
        arg->free_variables(vars, seen);
}

void ModError::free_variables(FVSet&, Seen&) const {

}

void SigError::free_variables(FVSet&, Seen&) const {

}

}
