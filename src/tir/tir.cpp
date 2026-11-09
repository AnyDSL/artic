#include "artic/tir/builder.h"
#include "artic/tir/scope.h"
#include "artic/tir/rewrite.h"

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

bool App::equals(const Def* other) const {
    if (auto other_app = other->isa<App>()) {
        if (applicand_ != other_app->applicand_)
            return false;
        if (args.size() != other_app->args.size())
            return false;
        for (size_t i = 0; i < args.size(); ++i) {
            if (args[i] != other_app->args[i])
                return false;
        }
        return true;
    }
    return false;
}

size_t App::hash() const {
    auto h = fnv::Hash().combine(typeid(*this).hash_code()).combine(applicand_);
    for (auto a : args)
        h.combine(a);
    return h;
}

Ctor::Ctor(const SigVar* ctor_sig) : ctor_sig(ctor_sig) {}

void Ctor::free_variables(FVSet& vars, Seen& seen) const {
    ctor_sig->free_variables(vars, seen);
}

Constructor::Constructor(LetRecBuilder& builder, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, const Node* body)
: CtorDef([&]() -> const SigVar* {
    Array<const SigVar*> dom(params.size());
    for (size_t i = 0; i < params.size(); i++) {
        dom[i] = Sig::from_node(builder, params[i], false);
    }
    return builder.ctor_signature(dom, body->kind());
}()), scope(scope), params(params), body_(body), transparent(transparent) {
    for (size_t i = 0; i < params.size(); i++) {
        assert(scope.is_in_scope(params[i]));
    }
}

std::tuple<const Var*, const Scope&> Constructor::peek_body() const {
    if (auto let_rec = artic::isa<const LetRec*>(body_)) {
        return let_rec->peek_body();
    }
    return {artic::as_dyn<const Var*>(body_), scope};
}

void Constructor::free_variables(FVSet& vars, Seen& seen) const {
    Ctor::free_variables(vars, seen);
    FVSet inner_vars;
    // we don't want to visit stuff we've seen before, but we do want to visit that stuff if we reach it from outside the module
    Seen inner_seen = seen;
    for (auto param : params)
        param->free_variables(inner_vars, seen);
    if (body_)
        body_->free_variables(inner_vars, inner_seen);
    // remove the variable from the inner FVs
    for (auto param : params)
        inner_vars.erase(param);
    // copy the remaining ones to the FV set
    for (auto fv : inner_vars) {
        vars.emplace(fv);
    }
}

CtorVar::CtorVar(Arena& arena, std::optional<ast::Identifier> id, const SigVar* sig)
    : Node(arena), Var(id), Ctor(sig) {}

bool CtorVar::can_bind(const Scope& scope, const Node* node) const {
    if (auto ctor = artic::isa<const Ctor*>(node)) {
        return ctor->ctor_sig->is_sub(ctor_sig);
    }
    return false;
}

void CtorVar::free_variables(FVSet& vars, Seen& seen) const {
    Ctor::free_variables(vars, seen);
    Var::free_variables(vars, seen);
}

struct Specializer : public Rewriter {
    LetRecBuilder& b;
    Scope& s;

    FrameGuard root_frame;
    Specializer(Arena&, Scope& s, LetRecBuilder& b) : Rewriter(b.arena, b.arena), b(b), s(s), root_frame(*this, b) {}

    const Var* lookup(const Var* var) const override {
        if (!var->binder->is_child_of(&s) && &s != var->binder)
            return var;
        return Rewriter::lookup(var);
    }

    const tir::Node* rewrite(Builder& b, const Def* old) override {
        return old->rewrite(*this, b);
    }
};

App::App(Builder& builder, const CtorVar* applicand, const ArrayRef<const Var*>& args)
    : applicand_(applicand), args(args) {
    if (auto ctor = match_ctor_var<Constructor>(builder.scope, applicand)) {
        if (ctor->transparent) {
            auto& dst = builder.enclosing_let_rec();
            applied_ = dst.maybe_schedule(ctor->instantiate_with<Specializer>(dst, args, dst));
        }
    }
}

void App::free_variables(FVSet& vars, Seen& seen) const {
    applicand_->free_variables(vars, seen);
    for (auto& arg : args)
        arg->free_variables(vars, seen);
}

const Node* Constructor::instantiate_into(Rewriter& r, Builder& b, ArrayRef<const Var*> args) const {
    for (size_t i = 0; i < params.size(); i++) {
        r.frame().insert(params[i], args[i]);
    }
    return r.instantiate_expr(b, body_);
}

LetRec::LetRec(Scope& scope, const ArrayRef<std::tuple<const Var*, const Node*>>& vars, const Node* in)
    : scope(scope), vars(vars), body_(in) {
    //assert(in->is_var() || in->isa<LetRec>());
    for (auto [var, def] : vars) {
        assert(var->can_bind(scope, def));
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

const CtorDef* resolve_ctor_var(const Scope& scope, const CtorVar* var) {
    return resolve_var(scope, var)->as<CtorDef>();
}

bool AliasVar::can_bind(const Scope& s, const Node* n) const {
    return true;
}

void AliasDef::free_variables(FVSet& set, Seen& seen) const {
    set.emplace(to);
}

std::tuple<const App*, const Var*, const Scope&> match_app_unapplied(const Scope& scope, const Var* var) {
    if (auto app = match_var<App>(scope, var)) {
        auto ctor = resolve_ctor_var(scope, app->applicand());
        auto [body, body_s] = ctor->as<Constructor>()->peek_body();
        return { app, body, body_s };
    }
    return { nullptr, var, scope };
}

}

}
