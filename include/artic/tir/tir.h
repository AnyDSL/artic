#ifndef ARTIC_TIR_H
#define ARTIC_TIR_H

#include <cstddef>
#include <unordered_set>
#include <variant>

#include "artic/ast.h"
#include "artic/cast.h"
#include "artic/hash.h"
#include "artic/array.h"

#include "thorin/debug.h"

namespace artic {

struct Emitter;
struct LazyEmitDef;

namespace tir {

struct Arena;
struct Builder;
struct LetRecBuilder;
struct Rewriter;
struct Printer;
struct Scope;
struct Var;
struct Sig;
struct Root;

log::Output& operator << (log::Output&, const Node&);

enum class NodeKind {
    Value,
    Type,
    Module,
    Key,
    Ptrn,
    Signature,
    Ctor,
    Alias,
};

static inline std::string kind2str(NodeKind kind) {
    switch (kind) {
        case NodeKind::Value: return "value";
        case NodeKind::Type: return "type";
        case NodeKind::Module: return "module";
        case NodeKind::Key: return "key";
        case NodeKind::Ptrn: return "ptrn";
        case NodeKind::Signature: return "signature";
        case NodeKind::Ctor: return "constructor";
        case NodeKind::Alias: return "alias";
    }
    return "";
}

/// Base class for all nodes. Types should be created by a `Arena`,
/// which will hash them and place them into a set. This makes nodes
/// comparable via pointer equality, as long as they were created with
/// the same `Arena` object.
struct Node {
    Arena& arena;
    size_t gid;

    Node(Arena& arena);

    virtual ~Node() {}

    virtual NodeKind kind() const = 0;

    virtual void print(Printer&) const = 0;

    virtual bool equals(const Node* other) const {
        return this == other;
    }

    virtual size_t hash() const {
        return fnv::Hash().combine(this);
    }

    using Seen = std::unordered_set<const Node*>;
    using FVSet = std::unordered_set<const Var*>;

    virtual void free_variables(FVSet&, Seen&) const = 0;

    FVSet free_variables() const {
        FVSet vars;
        Seen seen;
        free_variables(vars, seen);
        return vars;
    }

    /// Nodes that can't be bound are nodes whose corresponding variable would have
    /// to have free variables bound by the node!
    virtual bool can_be_bound() const { return true; }

    /// Prints the type on the console, for debugging.
    void dump() const;
    void dump_def() const;
    void dump_deep(int depth) const;
    void dump_fvs() const;
};

struct Var : virtual public Node, public DynCast<Var> {
    mutable const Scope* binder = nullptr;
    std::optional<ast::Identifier> id;

    virtual const Var* rebuild(Rewriter&, Builder&) const = 0;

    void free_variables(FVSet&, Seen&) const override;
    void print(Printer&) const override;
    virtual void print_head(Printer&) const = 0;

    virtual bool can_bind(const Scope&, const Node*) const = 0;

    Var(std::optional<ast::Identifier> id) : id(id) {}
};

struct Def : virtual public Node, public DynCast<Def> {
    virtual bool is_var() const final { return false; }
    virtual bool is_nominal() const = 0;
    virtual const Node* rewrite(Rewriter&, Builder&) const = 0;
    mutable const Var* bound_to = nullptr;

    bool equals(const Node* other) const final {
        auto other_def = artic::isa<const Def*>(other);
        if (other_def)
            return equals(other_def);
        return false;
    }

    virtual bool equals(const Def* other) const {
        return this == other;
    }

    Def() {}
};

struct PrimDef : virtual public Def {
    const Var* rewrite(Rewriter&, Builder&) const override = 0;
    bool is_nominal() const override { return false; };
};

struct NominalDef : virtual public Def {
    bool is_nominal() const override { return true; };
};

static inline bool schedulable(Node::FVSet& set) {
    for (auto fv : set) {
        if (!fv->binder)
            return false;
    }
    return true;
}

struct LetRec : virtual Node {
    const Scope& scope;
    Array<std::tuple<const Var*, const Node*>> vars;
    const Node* body_;

    virtual const Node* body() const { return body_; }
    virtual std::tuple<const Var*, const Scope&> peek_body() const;

    size_t hash() const override;
    bool equals(const Node* other) const override;

    virtual const Node* rewrite(Rewriter&, Builder&) const = 0;

    void free_variables(FVSet&, Seen&) const override;
    void print(Printer&) const override;

    bool can_be_bound() const override;

    LetRec(Scope&, const ArrayRef<std::tuple<const Var*, const Node*>>&, const Node*);
};

struct Ctor : virtual public Node {
    const SigVar* ctor_sig;
    NodeKind kind() const override { return NodeKind::Ctor; }

    void free_variables(FVSet&, Seen&) const override;

    Ctor(const SigVar* ctor_sig);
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

struct CtorVar : public Ctor, public Var {
    void print_head(Printer&) const override;

    const CtorVar* rebuild(Rewriter&, Builder&) const override;

    bool can_bind(const Scope&, const Node*) const override;

    void print(Printer&) const override;
    void free_variables(FVSet&, Seen&) const override;

    CtorVar(Arena&, std::optional<ast::Identifier>, const SigVar*);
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

struct Alias : virtual public Node {
    NodeKind kind() const override { return NodeKind::Alias; }
};

struct AliasVar : public Var, public Alias {
    void print_head(Printer&) const override;
    void print(Printer&) const override;

    const Var* rebuild(Rewriter&, Builder&) const override;
    bool can_bind(const Scope&, const Node*) const override;

    AliasVar(Arena& arena, std::optional<ast::Identifier> id) : Var(id), Alias(), Node(arena) {}
};

struct AliasDef : virtual public Def, public Alias {
    const Var* to;

    bool is_nominal() const override { return true; }
    const Node* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    void print(Printer&) const override;

    AliasDef(Arena& arena, const Var* to) : Def(), Alias(), Node(arena), to(to) {}
};

const CtorDef* resolve_ctor_var(const Scope&, const CtorVar*);

std::tuple<const App*, const Var*, const Scope&> match_app_unapplied(const Scope&, const Var*);


}

}

#endif
