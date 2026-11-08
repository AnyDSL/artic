#include "artic/tir/scope.h"

#include "artic/tir/values.h"
#include "artic/tir/types.h"
#include "artic/tir/module.h"

namespace artic::tir {

void Scope::insert(const Var* var, const Node* value) {
    assert(!value || value->can_be_bound());
    assert(!var->binder || var->binder == this);
    assert(!vars.contains(var) || (vars[var] == nullptr));
    vars[var] = value;
    var->binder = this;
    for (auto fv : var->Node::free_variables()) {
        assert(find_scope(fv) && "var has unbound free variables");
    }
    if (value) {
        for (auto fv : value->free_variables()) {
            assert(find_scope(fv) && "value has unbound free variables");
        }
        if (auto def = artic::isa<const Def*>(value)) {
            bound_defs[def] = var;
            assert(!def->bound_to || def->bound_to == var);
            def->bound_to = var;
        }
    }
}

const Node* Scope::lookup_var_single(const Var* var) const {
    auto found = vars.find(var);
    if (found != vars.end())
        return found->second;
    if (parent)
        return parent->lookup_var_single(var);
    return nullptr;
}

const Scope* Scope::find_scope(const Var* var) const {
    auto found = vars.find(var);
    if (found != vars.end())
        return this;
    if (parent)
        return parent->find_scope(var);
    return nullptr;
}

bool Scope::is_in_scope(const Var* var) const {
    return find_scope(var) != nullptr;
}

bool Scope::is_child_of(const Scope* other_scope) const {
    const Scope* s = this;
    while (s) {
        if (s == other_scope)
            return true;
        s = s->parent;
    }
    return false;
}

const Scope& Scope::root() const {
    const Scope* s = this;
    while (s->parent) {
        s = s->parent;
    }
    return *s;
}

std::tuple<const Var*, const Def*> Scope::lookup_var(const Var* var) const {
    while (true) {
        auto resolved = lookup_var_single(var);
        if (!resolved)
            return { var, nullptr };
        if (auto another_var = artic::isa<const Var*>(resolved))
            var = another_var;
        else
            return { var, artic::as_dyn<const Def*>(resolved) };
    }
}

std::tuple<const Var*, const Def*> Scope::lookup(const Node* node) const {
    if (auto def = artic::isa<const Def*>(node))
        return { nullptr, def };
    return lookup_var(artic::as_dyn<const Var*>(node));
}

const Def* Scope::resolve_var(const Var* var) const {
    auto [_, def] = lookup_var(var);
    assert(def);
    return def;
}

const Scope* unify_scopes(const Scope* l, const Scope* r) {
    if (l == r)
        return l;
    std::vector<const Scope*> lpath;
    for (; l; l = l->parent) {
        lpath.emplace(lpath.begin(), l);
    }
    std::vector<const Scope*> rpath;
    for (; r; r = r->parent) {
        rpath.emplace(rpath.begin(), r);
    }
    const Scope* best = nullptr;
    for (size_t i = 0; i < lpath.size() && i < rpath.size(); i++) {
        if (lpath[i] != rpath[i])
            return nullptr;
        best = lpath[i];
    }
    if (lpath.size() > rpath.size())
        return lpath.back();
    return rpath.back();
}

Scope& Scope::new_child(std::string name) {
    auto& ref = child_scopes.emplace_back(std::make_unique<Scope>(this, name));
    return *ref;
}

void Scope::dump() const {
    printf("scope %s", name.c_str());
    for (auto& [var, value] : vars) {
        var->dump();
        if (value) {
            printf(" = ");
            value->dump();
        }
        printf(", ");
    }
    printf("\n");
    if (parent)
        parent->dump();
}

int Scope::depth() const {
    int depth = 0;
    const Scope* s = this;
    while (s->parent) {
        depth++;
        s = s->parent;
    }
    return depth;
}

}
