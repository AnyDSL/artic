#ifndef ARTIC_TIR_UNIFY_H
#define ARTIC_TIR_UNIFY_H

#include "artic/tir/type.h"
#include "artic/cast.h"

namespace artic::tir {

struct UnifyVar : public artic::Cast<UnifyVar> {
    virtual const Var* resolve() = 0;
};

struct UnifyTypeVar : public UnifyVar {
    UnifyTypeVar(Builder&, const TypeVar*);

    bool constraint(const TypeVar*, TypeVariance);

    const TypeVar* resolve() override;
private:
    const TypeVar* subject;
    const TypeVar* result = nullptr;
    TypeBounds bounds;
};

struct UnifyFrame {
    UnifyFrame(Builder&, const CtorVar*);
    UnifyFrame(Builder&, const Constructor*);

    Array<const Var*> resolve();

    const Constructor* ctor;
    Array<std::unique_ptr<UnifyVar>> unified;
};

struct UnifyState {
    Builder& builder;
    std::vector<UnifyFrame*> sub;
    std::vector<UnifyFrame*> super;
};

const TypeVar* join_types(Builder&, const TypeVar*, const TypeVar*);

// bool unify_signatures(Builder&, const SigVar*, const SigVar*&);
bool can_unify_signatures(Builder&, const SigVar*, const SigVar*);


}

#endif
