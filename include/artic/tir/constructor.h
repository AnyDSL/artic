#ifndef ARTIC_TIR_CONSTRUCTOR_H
#define ARTIC_TIR_CONSTRUCTOR_H

#include "artic/tir/tir.h"

namespace artic::tir {

struct Ctor : virtual public Node {
    const SigVar* ctor_sig;
    NodeKind kind() const override { return NodeKind::Ctor; }

    void free_variables(FVSet&, Seen&) const override;

    Ctor(const SigVar* ctor_sig);
};

struct CtorVar : public Ctor, public Var {
    void print_head(Printer&) const override;

    const CtorVar* rebuild(Rewriter&, Builder&) const override;

    bool can_bind(Builder&, const Node*) const override;

    void print(Printer&) const override;
    void free_variables(FVSet&, Seen&) const override;

    CtorVar(Arena&, std::optional<ast::Identifier>, const SigVar*);
};

struct CtorDef : public Ctor, virtual public Def {
    CtorDef(const SigVar* sig) : Ctor(sig), Def() {}
};

struct Constructor : public CtorDef, NominalDef {
    Scope& scope;
    bool transparent;
    Array<const Var*> params;
    mutable const Node* body_;

    virtual const Node* body() const { return body_; }
    virtual std::tuple<const Var*, const Scope&> peek_body() const;

    void print(Printer&) const override;
    void free_variables(FVSet&, Seen&) const override;

    template<typename T, typename... Args>
    const Node* instantiate_with(Builder& builder, ArrayRef<const Var*> args, Args&&... xtra_args) const {
        T s(arena, scope, xtra_args...);
        return instantiate_into(s, builder, args);
    }

    Constructor(LetRecBuilder&, Scope&, bool, const ArrayRef<const Var*>&, const Node*);

private:
    const Node* instantiate_into(Rewriter&, Builder&, ArrayRef<const Var*> args) const;
};

struct App : public PrimDef {
    const CtorVar* applicand_;
    Array<const Var*> args;

    const CtorVar* applicand() const { return applicand_; };
    virtual const Var* applied() const { return applied_; }

    size_t hash() const override;
    bool equals(const Def* other) const override;
    void print(Printer&) const override;
    void free_variables(FVSet&, Seen&) const override;

    App(Builder&, const CtorVar*, const ArrayRef<const Var*>&);
private:
    const Var* applied_ = nullptr;
};

struct CtorApp : public App, public CtorDef {
    void free_variables(FVSet&, Seen&) const override;

    CtorApp(Builder&, const CtorVar*, const ArrayRef<const Var*>&);
};

}

#endif
