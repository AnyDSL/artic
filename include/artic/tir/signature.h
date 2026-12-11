#ifndef ARTIC_TIR_SIGNATURE_H
#define ARTIC_TIR_SIGNATURE_H

#include "artic/tir/tir.h"
#include "artic/tir/constructor.h"

namespace artic::tir {

struct LetRecSig;

using SigExpr = std::variant<const LetRecSig*, const SigVar*>;
const Sig* as_sig(const SigExpr&);
SigExpr as_sigexpr(const Sig*);

struct ModCtor;

struct Key : virtual public Node {
    std::string name;

    void print(Printer&) const override;
    const Key* rewrite(Rewriter&) const;
    void free_variables(FVSet&, Seen&) const override {}

    size_t hash() const override;
    bool equals(const Node* other) const override;

    NodeKind kind() const override { return NodeKind::Key; }

    Key(Arena& arena, const std::string& name) : Node(arena), name(name) {}
};

struct Sig : virtual Node {
    NodeKind kind() const override { return NodeKind::Signature; }

    //virtual NodeKind element_kind() const = 0;
    /// subtyping, but for signatures

    const Node* to_error(Builder&) const;

    static const SigVar* from_node(Builder&, const Var*, bool public_interface = true);
    static const SigVar* import_sig(LetRecBuilder&, const ModCtor*);
};

bool signature_implements(const SigVar*, const SigVar*);

struct SigVar : public Sig, public Var {
    void print_head(Printer&) const override;

    const SigVar* rebuild(Rewriter&, Builder&) const override;

    bool can_bind(UnifyState&, const Node*) const override;

    SigVar(Builder&, std::optional<ast::Identifier> id);
};

struct SigDef : public Sig, virtual public Def {
};

struct ValueSignature : public SigDef, PrimDef {
    const TypeVar* value_type = nullptr;

    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer& p) const override;
    const SigVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    //NodeKind element_kind() const override { return NodeKind::Value; }

    ValueSignature(Builder&, const TypeVar*);
};

struct TypeSignature : public SigDef, PrimDef {
    const TypeVar* type = nullptr;

    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer& p) const override;
    const SigVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    //NodeKind element_kind() const override { return NodeKind::Type; }

    TypeSignature(Builder&, const TypeVar*);
};

struct ModSignature : public SigDef, PrimDef {
    bool nominal;
    NominalLoc loc;
    std::unordered_map<const Key*, const SigVar*> elems;
    std::unordered_set<const SigVar*> implements;

    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer& p) const override;
    const SigVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    //NodeKind element_kind() const override { return NodeKind::Module; }

    const SigVar* lookup(const Key*) const;
    const Key* lookup_key(const ast::Identifier&) const;

    ModSignature(Builder&, NominalLoc, bool, std::unordered_map<const Key*, const SigVar*>&&, std::unordered_set<const SigVar*>&&);
};

struct CtorSignature : public SigDef, PrimDef {
    Array<NodeKind> dom;
    std::variant<const SigVar*, NodeKind> codom;

    int depth(const Scope&) const;

    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer& p) const override;
    const SigVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    CtorSignature(Builder&, const ArrayRef<NodeKind>&, std::variant<const SigVar*, NodeKind>);
};

struct SignatureConstructor : public Constructor {
    void print(Printer&) const override;
    const SignatureConstructor* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const Sig* body() const override {
        return as_dyn<const Sig*>(Constructor::body());
    }

    SigExpr body_expr() const {
        return as_sigexpr(body());
    }

    SignatureConstructor(Builder&, NominalLoc, Scope&, const ArrayRef<const Var*>&, SigExpr);
};

struct LetRecSig : public Sig, public LetRec {
    const Sig* body() const override {
        return as_dyn<const Sig*>(LetRec::body());
    }

    SigExpr body_expr() const {
        return as_sigexpr(body());
    }

    bool equals(const Node* other) const override;
    const Sig* rewrite(Rewriter&, Builder&) const override;

    void free_variables(FVSet&, Seen&) const override;

    LetRecSig(Builder&, Scope&, const ArrayRef<std::tuple<const Var*, const Node*>>&, SigExpr);
};

struct IncompleteSignature : public SigDef, NominalDef {
    const CtorVar* ctor;

    // size_t hash() const override;
    // bool equals(const Def*) const override;
    void print(Printer& p) const override;
    const IncompleteSignature* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    IncompleteSignature(Builder&, NominalLoc, const CtorVar*);
};

struct SigApp : public SigDef, App {
    void print(Printer& p) const override;
    const Var* rewrite(Rewriter&, Builder&) const override;

    const SigVar* applied() const override {
        return App::applied()->as<SigVar>();
    }

    SigApp(Builder&, const CtorVar*, const ArrayRef<const Var*>&);
};

struct SigError : public SigDef, public PrimDef {
    void print(Printer&) const override;
    const SigVar* rewrite(Rewriter&, Builder&) const override;

    void free_variables(FVSet&, Seen&) const override;

    SigError(Arena&);
};

}

#endif
