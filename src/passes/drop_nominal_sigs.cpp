#include "artic/tir/passes.h"
#include "artic/tir/rewrite.h"
#include "artic/tir/inspect.h"

namespace artic::tir {

struct DropNominalSignatures : public Rewriter {
    DropNominalSignatures(Arena& src, Arena& dst) : Rewriter(src, dst) {}

    const Node* rewrite(Builder& builder, const Def* old) override {
        if (auto mod_signature = old->isa<ModSignature>()) {
            std::unordered_map<const Key*, const SigVar*> nelems;
            for (auto [key, sig] : mod_signature->elems) {
                nelems.emplace(instantiate_key(key), instantiate_var(sig));
            }
            std::unordered_set<const SigVar*> nimplements;
            for (auto sig : mod_signature->implements) {
                nimplements.emplace(instantiate_var(sig));
            }
            return builder.module_signature(false, std::move(nelems), std::move(nimplements));
        }
        if (auto mod_cast = old->isa<ModCast>())
            return instantiate_var(mod_cast->src);

        return old->rewrite(*this, builder);
    }

};

bool drop_nominal_signatures(std::unique_ptr<Root>& root) {
    std::unique_ptr<Root> new_root = std::make_unique<Root>();
    DropNominalSignatures r(*root->arena, *new_root->arena);
    r.instantiate(*new_root, *root);
    root = std::move(new_root);
    return true;
}

}
