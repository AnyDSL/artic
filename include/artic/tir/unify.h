#ifndef ARTIC_TIR_UNIFY_H
#define ARTIC_TIR_UNIFY_H

#include "artic/tir/type.h"

namespace artic::tir {

struct UnifyFrame {
    const SignatureConstructor* ctor;
    Array<const Var*> unified;
};

struct UnifyState {
    Builder& builder;
    std::vector<UnifyFrame*> frames;
};

const TypeVar* join_types(Builder&, const TypeVar*, const TypeVar*);

// bool unify_signatures(Builder&, const SigVar*, const SigVar*&);
bool can_unify_signatures(Builder&, const SigVar*, const SigVar*);


}

#endif
