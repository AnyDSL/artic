#include "artic/tir/builder.h"
#include "artic/tir/scope.h"
#include "artic/tir/rewrite.h"
#include "artic/tir/unify.h"

namespace artic {

namespace tir {

Root::Root() : arena(std::make_unique<Arena>()), scope(nullptr, "root") {

}

Node::Node(Arena& arena) : arena(arena), gid(arena.alloc_gid()) {}

void Var::free_variables(FVSet& vars, Seen& seen) const {
    vars.emplace(this);
}

void LetRec::free_variables(FVSet& vars, Seen& seen) const {
    FVSet inner_vars;
    // we don't want to visit stuff we've seen before, but we do want to visit that stuff if we reach it from outside the module
    Seen inner_seen = seen;
    for (auto  [var, def] : this->vars) {
        // free variables of the variable themselves matter
        var->free_variables(inner_vars, seen);
        def->free_variables(inner_vars, inner_seen);
    }
    // remove the module variables from the inner FVs
    for (auto [var, _] : this->vars) {
        inner_vars.erase(var);
    }
    // copy the remaining ones to the FV set
    for (auto fv : inner_vars) {
        vars.emplace(fv);
    }
}

bool LetRec::can_be_bound() const {
    auto fvs = Node::free_variables();
    for (auto var : fvs) {
        if (var->binder->is_child_of(&scope))
            return false;
    }
    return true;
}

LetRec::LetRec(Builder& builder, Scope& scope, const ArrayRef<std::tuple<const Var*, const Node*>>& vars, const Node* in)
    : scope(scope), vars(vars), body_(in) {
    //assert(in->is_var() || in->isa<LetRec>());
    for (auto [var, def] : vars) {
        UnifyState us(builder);
        assert(var->can_bind(us, def));
    }
}

std::tuple<const Var*, const Scope&> LetRec::peek_body() const {
    if (auto let_rec = artic::isa<const LetRec*>(body_)) {
        return let_rec->peek_body();
    }
    return {artic::as_dyn<const Var*>(body_), scope};
}

size_t LetRec::hash() const {
    auto h = fnv::Hash();
    for (auto [var, value] : vars) {
        h = h.combine(var->hash()).combine(value->hash());
    }
    h = h.combine(body_->hash());
    return h;
}

bool LetRec::equals(const Node* other) const {
    if (auto other_let_rec = artic::isa<const LetRec*>(other)) {
        // TODO, naming-agnostic matches ?
        return this == other;
    }
    return false;
}

}

}
