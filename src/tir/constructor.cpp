#include "artic/tir/constructor.h"

#include "artic/tir/inspect.h"
#include "artic/tir/builder.h"
#include "artic/tir/rewrite.h"
#include "artic/tir/unify.h"

namespace artic::tir {

const Ctor* as_ctor(const CtorExpr& expr) {
    if (auto letrec = std::get_if<const LetRecCtor*>(&expr)) {
        return *letrec;
    }
    return std::get<const CtorVar*>(expr);
}

CtorExpr as_ctorexpr(const Ctor* ctor) {
    assert(ctor);
    if (auto letrec = artic::isa<const LetRecCtor*>(ctor))
        return letrec;
    return artic::as<const CtorVar*>(ctor);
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

std::tuple<const Var*, const Scope&> App::peek_applicand_deep(const Scope& scope) const {
    const Scope* s = &scope;
    const Var* var = applicand();
    assert(var->isa<CtorVar>());
    const CtorSignature* ctor_sig = match_sig_var<CtorSignature>(*s, var->as<CtorVar>()->ctor_sig);
    assert(ctor_sig);
    while (!holds_alternative<NodeKind>(ctor_sig->codom)) {
        auto c = match_ctor_var<Constructor>(*s, var->as<CtorVar>());
        auto [peeked, peeked_s] = c->peek_body();
        var = peeked;
        s = &peeked_s;
        ctor_sig = ctor_sig = match_sig_var<CtorSignature>(*s, std::get<const SigVar*>(ctor_sig->codom));
    }
    auto c = match_ctor_var<Constructor>(*s, var->as<CtorVar>());
    auto [peeked, peeked_s] = c->peek_body();
    return {peeked, peeked_s};
}

Ctor::Ctor(const SigVar* ctor_sig) : ctor_sig(ctor_sig) {}

void Ctor::free_variables(FVSet& vars, Seen& seen) const {
    ctor_sig->free_variables(vars, seen);
}

Constructor::Constructor(LetRecBuilder& builder, NominalLoc loc, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, const Node* body)
: CtorDef([&]() -> const SigVar* {
    Array<NodeKind> dom(params.size());
    for (size_t i = 0; i < params.size(); i++) {
        dom[i] = params[i]->kind();
    }
    if (body->kind() == NodeKind::Ctor) {
        auto as_ctor = artic::as_dyn<const Ctor*>(body);
        return builder.ctor_signature(dom, as_ctor->ctor_sig);
    }
    assert(body->kind() != NodeKind::Ctor);
    return builder.ctor_signature(dom, body->kind());
}()), NominalDef(loc), scope(scope), params(params), body_(body), transparent(transparent) {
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

ConstructorConstructor::ConstructorConstructor(Builder& builder, NominalLoc loc, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, CtorExpr expr)
    : Constructor(builder.enclosing_let_rec(), loc, scope, transparent, params, as_ctor(expr)), Node(builder.arena) {}

LetRecCtor::LetRecCtor(Builder& builder, Scope& scope, const ArrayRef<std::tuple<const Var*, const Node*>>& contents, CtorExpr expr)
    : Node(builder.arena), Ctor(as_ctor(expr)->ctor_sig), LetRec(builder, scope, contents, as_ctor(expr)) {}

bool LetRecCtor::equals(const Node* other) const {
    if (auto other_lrc = artic::isa<const LetRecCtor*>(other)) {
        return LetRec::equals(other_lrc);
    }
    return false;
}

void LetRecCtor::free_variables(FVSet& vars, Seen& seen) const {
    LetRec::free_variables(vars, seen);
}

CtorVar::CtorVar(Arena& arena, std::optional<ast::Identifier> id, const SigVar* sig)
    : Node(arena), Var(id), Ctor(sig) {}

bool CtorVar::can_bind(UnifyState& us, const Node* node) const {
    if (auto ctor = artic::isa<const Ctor*>(node)) {
        return unify_signatures(ctor->ctor_sig, ctor_sig, &us);
    }
    return false;
}

void CtorVar::free_variables(FVSet& vars, Seen& seen) const {
    Ctor::free_variables(vars, seen);
    Var::free_variables(vars, seen);
}

struct Specializer : public Rewriter {
    Specializer(Arena& arena) : Rewriter(arena, arena) {}

    const Var* lookup(const Var* var) const override {
        auto done =  Rewriter::lookup(var);
        if (done)
            return done;
        if (!lookup_pending(var))
            return var;
        return nullptr;
    }

    const tir::Node* rewrite(Builder& b, const Def* old) override {
        return old->rewrite(*this, b);
    }
};

bool check_app(UnifyState& us, const Scope& scope, const SigVar* applicand_sig, const CtorVar* applicand, const ArrayRef<const Var*>& args) {
    auto ctor_sig = match_sig_var<CtorSignature>(scope, applicand_sig);
    assert(ctor_sig);
    if (args.size() < ctor_sig->dom.size())
        return false;

    for (size_t i = 0; i < ctor_sig->dom.size(); i++) {
        if (args[i]->kind() != ctor_sig->dom[i])
            return false;
    }

    auto recurse_codom = std::get_if<const SigVar*>(&ctor_sig->codom);

    const Scope* next_scope = &scope;
    const CtorVar* next_applicand = nullptr;
    if (applicand) {
        auto ctor = match_ctor_var<Constructor>(scope, applicand);
        if (ctor) {
            for (size_t i = 0; i < ctor->params.size(); i++) {
                bool ok = ctor->params[i]->can_bind(us, args[i]);
                assert(ok);
            }
            if (recurse_codom) {
                us.super.push_back(std::make_unique<UnifyFrame>(us.builder, ctor));
                auto& uf = *us.super.back();
                for (size_t i = 0; i < ctor->params.size(); i++) {
                    uf.unified[i]->constrain(args[i], us);
                }

                //std::tie(next_applicand, *next_scope) = ctor->peek_body();
                auto [next_applicand_, next_scope_] = ctor->peek_body();
                next_applicand = next_applicand_->as<CtorVar>();
                next_scope = &next_scope_;

                return check_app(us, *next_scope, *recurse_codom, next_applicand, args.skip_front(ctor_sig->dom.size()));
            }
        }
    }

    if (recurse_codom) {
        return check_app(us, *next_scope, *recurse_codom, next_applicand, args.skip_front(ctor_sig->dom.size()));
    }
    return true;
}

App::App(Builder& builder, const CtorVar* applicand, const ArrayRef<const Var*>& args)
    : applicand_(applicand), args(args) {
    UnifyState us(builder);
    assert(check_app(us, builder.scope, applicand->ctor_sig, applicand, args) && "invalid application");
    if (auto [chain, ctor, _] = match_ctor_chain<Constructor>(builder.scope, applicand); ctor) {
        if (ctor->transparent) {
            auto& dst = builder.enclosing_let_rec();
            Specializer specializer(arena);
            auto instantiated = specializer.with_chain_args<const Var*>(dst, chain, args, [&]() -> const Var* {
                auto [body, _] = ctor->peek_body();
                return specializer.instantiate_var(body);
            });
            applied_ = instantiated;
        }
    } else {
        // assert(false);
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

}
