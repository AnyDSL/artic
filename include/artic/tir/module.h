#ifndef ARTIC_TIR_MODULE_H
#define ARTIC_TIR_MODULE_H

#include "artic/tir/tir.h"
#include "artic/tir/constructor.h"

namespace artic::tir {

struct Type;
struct Value;
struct ModVar;
struct Mod;
struct ValueVar;
struct TypeVar;
struct Module;

struct LetRecMod;

using ModExpr = std::variant<const LetRecMod*, const ModVar*>;
const Mod* as_mod(const ModExpr&);
ModExpr as_modexpr(const Mod*);

struct Mod : virtual public Node {
    NodeKind kind() const override { return NodeKind::Module; }

    virtual const SigVar* signature() const = 0;
    virtual void emit(Emitter&) const = 0;

    Mod() {}
};

struct ModVar : public Mod, public Var {
    const SigVar* signature_;

    void print(Printer&) const override;
    void print_head(Printer&) const override;
    const ModVar* rebuild(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;
    const SigVar* signature() const override;
    void emit(Emitter&) const override;

    bool can_bind(UnifyState&, const Node*) const override;

    ModVar(Builder&, std::optional<ast::Identifier> id, const SigVar*);
};

struct ModDef : public Mod, virtual public Def {

};

struct Module : public ModDef, NominalDef {
    const ast::ModDecl* decl;
    std::unordered_map<const Key*, const Var*> decls;

    const Var* lookup(const Key*) const;

    const SigVar* signature() const override;

    void print(Printer&) const override;
    const Module* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    void emit(Emitter&) const override;

    Module(Builder&, std::unordered_map<const Key*, const Var*>&&, const SigVar*, const ast::ModDecl*);
    Module(const Module&) = delete;
private:
    const SigVar* signature_ = nullptr;
};

struct ModAccess : virtual Node, PrimDef {
    const ModVar* mod;
    const Key* key;

    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer&) const override;
    void free_variables(FVSet&, Seen&) const override;

    ModAccess(Builder&, const ModVar*, const Key*);
};

struct ModModAccess : public ModAccess, public ModDef {
    const SigVar* signature_;
    const SigVar* signature() const override;
    void emit(Emitter&) const override;

    bool equals(const Def*) const override;
    const ModVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    ModModAccess(Builder&, const ModVar*, const Key*);
};

struct ModCtor : public Constructor {
    void print(Printer&) const override;
    const ModCtor* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const Mod* body() const override {
        return as_dyn<const Mod*>(Constructor::body());
    }

    ModExpr body_expr() const {
        return as_modexpr(body());
    }

    ModCtor(Builder&, Scope&, const ArrayRef<const Var*>&, ModExpr);
};

struct ModApp : public ModDef, public App {
    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer&) const override;
    const ModVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;
    void emit(Emitter&) const override;

    const SigVar* signature() const override;

    ModApp(Builder&, const CtorVar*, const ArrayRef<const Var*>& args);
private:
    const SigVar* signature_;
    mutable const Mod* instantiated_ = nullptr;
    friend Emitter;
};

struct ModCast : public ModDef, public PrimDef {
    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer&) const override;
    const ModVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;
    void emit(Emitter&) const override;

    const SigVar* signature() const override;

    ModCast(Builder&, const SigVar*, const ModVar*);
    const SigVar* dst;
    const ModVar* src;
};

struct LetRecMod : public Mod, public LetRec {
    const Mod* body() const override {
        return as_dyn<const Mod*>(LetRec::body());
    }

    ModExpr body_expr() const {
        return as_modexpr(body());
    }

    const SigVar* signature() const override {
        return body()->signature();
    }
    void emit(Emitter&) const override;

    bool equals(const Node* other) const override;
    const Mod* rewrite(Rewriter&, Builder&) const override;

    void free_variables(FVSet&, Seen&) const override;

    LetRecMod(Builder&, Scope&, const ArrayRef<std::tuple<const Var*, const Node*>>&, ModExpr);
};

struct ModError : public ModDef, PrimDef {
    const SigVar* signature_;

    size_t hash() const override;
    bool equals(const Def*) const override;
    void print(Printer&) const override;
    const ModVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const SigVar* signature() const override;
    void emit(Emitter&) const override;

    ModError(Builder&);
};

}

#endif
