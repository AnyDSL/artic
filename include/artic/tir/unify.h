#ifndef ARTIC_TIR_UNIFY_H
#define ARTIC_TIR_UNIFY_H

#include "artic/tir/type.h"
#include "artic/tir/signature.h"
#include "artic/cast.h"

namespace artic::tir {

struct UnifyVar : public artic::Cast<UnifyVar> {
    UnifyVar(NodeKind kind) : kind(kind) {}
    virtual bool constrain(const Var*) = 0;
    virtual const Var* resolve() const = 0;

    virtual std::unique_ptr<UnifyVar> clone(Builder&) = 0;

    virtual ~UnifyVar() {}
    NodeKind kind;
};

struct UnifyVarDefault : public UnifyVar {
    UnifyVarDefault(NodeKind);

    bool constrain(const Var*) override;
    const Var* resolve() const override;

    std::unique_ptr<UnifyVar> clone(Builder&) override;

    const Var* result = nullptr;
};

/*struct UnifyVarImplSignature : public UnifyVar {
    UnifyVarImplSignature(const Scope& scope, const SigVar* sig, std::shared_ptr<SymbolTable> table);
    const Scope& scope;
    const SigVar* sig;
    std::shared_ptr<SymbolTable> table;

    bool constrain(const Var*) override;
    const ModVar* resolve(UnifyState&) override;

    std::unique_ptr<UnifyVar> clone(Builder&) override;

    const ModVar* result = nullptr;
};*/

struct UnifyTypeVar : public UnifyVar {
    UnifyTypeVar(Builder&);

    bool constrain(const Var*) override;
    bool constrain_with_variance(const TypeVar*, TypeVariance);

    std::unique_ptr<UnifyVar> clone(Builder&) override;

    const TypeVar* resolve() const override;
private:
    const TypeVar* result = nullptr;
    TypeBounds bounds;
};

struct UnifyFrame {
    // UnifyFrame(Builder&, const CtorVar*);
    UnifyFrame(Builder&, const Constructor*);
    UnifyFrame(Builder&, const CtorSignature*);

    std::tuple<bool, Array<const Var*>> resolve(UnifyState&);

    const Constructor* ctor;
    Array<std::unique_ptr<UnifyVar>> unified;
};

struct UnifyState {
    Builder& builder;
private:
    struct Internal {
        std::vector<std::unique_ptr<UnifyFrame>> sub;
        std::vector<std::unique_ptr<UnifyFrame>> super;
    };
    std::optional<Internal> internal_;
public:
    std::vector<std::unique_ptr<UnifyFrame>>& sub;
    std::vector<std::unique_ptr<UnifyFrame>>& super;

    UnifyState(Builder& builder) : builder(builder), internal_(Internal{}), sub(internal_->sub), super(internal_->super) {}
    UnifyState(const UnifyState&) = delete;

    UnifyState flipped() const {
        return UnifyState(builder, super, sub);
    }
private:
    UnifyState(Builder& builder, std::vector<std::unique_ptr<UnifyFrame>>& sub, std::vector<std::unique_ptr<UnifyFrame>>& super) : builder(builder), sub(sub), super(super) {}
};

const TypeVar* join_types(Builder&, const TypeVar*, const TypeVar*);

// bool unify_signatures(Builder&, const SigVar*, const SigVar*&);
bool can_unify_signatures(Builder&, const SigVar*, const SigVar*);
bool enter_incomplete_signatures(bool, const Scope&, const SigVar*, UnifyState&, std::function<bool(const Scope&, const SigVar*)>);

bool unify_types(const TypeVar* t, const TypeVar* other, UnifyState* us);
bool unify_modules(const ModVar* t, const ModVar* other, UnifyState* us);
bool unify_signatures(const SigVar* s, const SigVar* other, UnifyState* us);

}

#endif
