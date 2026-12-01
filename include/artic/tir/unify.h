#ifndef ARTIC_TIR_UNIFY_H
#define ARTIC_TIR_UNIFY_H

#include "artic/tir/type.h"
#include "artic/tir/signature.h"
#include "artic/cast.h"

namespace artic::tir {

struct UnifyVar : public artic::Cast<UnifyVar> {
    UnifyVar(NodeKind kind) : kind(kind) {}
    virtual bool constrain(const Var*, UnifyState& us) = 0;
    virtual std::tuple<bool, const Var*> resolve(UnifyState& us) const = 0;

    virtual std::unique_ptr<UnifyVar> clone(Builder&) = 0;

    virtual ~UnifyVar() {}
    NodeKind kind;
};

/*struct UnifyVarDefault : public UnifyVar {
    UnifyVarDefault(NodeKind);

    bool constrain(const Var*) override;
    const Var* resolve() const override;

    std::unique_ptr<UnifyVar> clone(Builder&) override;

    const Var* result = nullptr;
};*/

struct UnifyModVar : public UnifyVar {
    UnifyModVar(Builder&, const SigVar* sig);

    bool constrain(const Var*, UnifyState& us) override;
    bool constrain_member(const Key* key, const Var* var, UnifyState& us);

    std::tuple<bool, const Var*> resolve(UnifyState& us) const override;

    std::unique_ptr<UnifyVar> clone(Builder&) override;

    using Constraint = std::tuple<const Key*, const Var*>;
    std::vector<Constraint> constraints;

    bool validate_constraints(UnifyState& us) const;
    bool validate_constraint(UnifyState& us, Constraint) const;

    const SigVar* signature = nullptr;
    const ModVar* result = nullptr;
};

struct UnifyTypeVar : public UnifyVar {
    UnifyTypeVar(Builder&);

    bool constrain(const Var*, UnifyState& us) override;
    bool constrain_with_variance(const TypeVar*, TypeVariance);

    std::unique_ptr<UnifyVar> clone(Builder&) override;

    std::tuple<bool, const Var*> resolve(UnifyState& us) const override;
private:
    const TypeVar* result = nullptr;
    TypeBounds bounds;
};

struct UnifyFrame {
    // UnifyFrame(Builder&, const CtorVar*);
    UnifyFrame(Builder&, const Constructor*);
    UnifyFrame(Builder&, const CtorSignature*);

    std::tuple<bool, Array<const Var*>> resolve(UnifyState&, bool) const;
    std::unique_ptr<UnifyFrame> clone(Builder&);

    const Constructor* ctor;
    const CtorSignature* ctor_sig;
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
    std::unique_ptr<UnifyState> clone();
private:
    UnifyState(Builder& builder, std::vector<std::unique_ptr<UnifyFrame>>& sub, std::vector<std::unique_ptr<UnifyFrame>>& super) : builder(builder), sub(sub), super(super) {}
};

const TypeVar* join_types(Builder&, const TypeVar*, const TypeVar*);

// bool unify_signatures(Builder&, const SigVar*, const SigVar*&);
bool can_unify_signatures(Builder&, const SigVar*, const SigVar*);
bool enter_incomplete_signatures(bool, bool, const Scope&, const SigVar*, UnifyState&, std::function<bool(const Scope&, const SigVar*, UnifyState&)>);

bool unify_types(const TypeVar* t, const TypeVar* other, UnifyState* us);
bool unify_modules(const ModVar* t, const ModVar* other, UnifyState* us);
bool unify_signatures(const SigVar* s, const SigVar* other, UnifyState* us);

}

#endif
