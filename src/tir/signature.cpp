#include "artic/tir/signature.h"
#include "artic/tir/inspect.h"
#include "artic/tir/builder.h"

namespace artic::tir {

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

ModSignature::ModSignature(Builder& builder, NominalLoc loc, bool nominal, std::unordered_map<const Key*, const SigVar*>&& elems, std::unordered_set<const SigVar*>&& implements)
    : Node(builder.arena), SigDef(), PrimDef(), loc(loc), nominal(nominal), elems(std::move(elems)), implements(std::move(implements))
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

IncompleteSignature::IncompleteSignature(Builder& builder, NominalLoc loc, const CtorVar* var) : SigDef(), Node(builder.arena), NominalDef(loc), ctor(var) {}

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

SignatureConstructor::SignatureConstructor(Builder& builder, NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, SigExpr expr) : Constructor(builder.enclosing_let_rec(), loc, scope, true, params, as_sig(expr)), Node(builder.arena) {}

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

}
