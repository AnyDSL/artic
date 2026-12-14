#include "artic/bind.h"
#include "artic/ast.h"
#include "artic/array.h"
#include "artic/overloads.h"

namespace artic {

bool NameBinder::run(ast::ModDecl& mod) {
    bind(mod);
    return errors == 0;
}

void NameBinder::bind_head(ast::Decl& decl) {
    decl.bind_head(*this);
}

void NameBinder::bind(ast::Node& node) {
    if (node.bound)
        return;
    if (node.attrs)
        node.attrs->bind(*this);
    node.bind(*this);
    node.bound = true;
}

void NameBinder::pop_scope() {
    for (auto& pair : scopes_.back()->symbols) {
        auto decl = pair.second.decl;
        if (pair.second.use_count == 0 &&
            scopes_.back()->parent &&
            !decl->isa<ast::FieldDecl>() &&
            !decl->isa<ast::OptionDecl>()) {
            warn(decl->loc, "unused identifier '{}'", pair.first);
            note("prefix unused identifiers with '_'");
        }
    }
    scopes_.pop_back();
}

void NameBinder::insert_symbol(ast::NamedDecl& decl, const std::string& name) {
    assert(!scopes_.empty());
    assert(!name.empty());

    // Do not bind anonymous variables
    if (name[0] == '_') return;

    auto shadow_symbol = find_symbol(name);
    if (!scopes_.back()->insert(name, Symbol(&decl))) {
        error(decl.loc, "identifier '{}' already declared", name);
        note(shadow_symbol->decl->loc, "previously declared here");
    } else if (
        warn_on_shadowing && shadow_symbol &&
        decl.isa<ast::PtrnDecl>() && !shadow_symbol->decl->is_top_level) {
        warn(decl.loc, "declaration shadows identifier '{}'", name);
        note(shadow_symbol->decl->loc, "previously declared here");
    }
}

namespace ast {

// Path ----------------------------------------------------------------------------

void Path::bind(NameBinder& binder) {
    symbol_table = binder.current_scope();
    if (elems.front().is_super()) {
        auto mod = binder.cur_mod;
        if (!mod->super)
            binder.error(elems.front().id.loc, "top-level module has no super-module");
        else
            start_decl = mod->super;
    } else if (elems.front().is_wildcard()) {
        binder.error(elems.front().loc, "wildcards cannot appear at the start of a path!");
    } else {
        auto symbol = binder.find_symbol(elems.front().id.name);
        if (!symbol) {
            binder.error(elems.front().id.loc, "unknown identifier '{}'", elems.front().id.name);
            if (auto similar = binder.find_similar_symbol(elems.front().id.name))
                binder.note("did you mean '{}'?", similar->decl->id.name);
        } else
            start_decl = symbol->decl;
    }

    NamedDecl* decl = binder.cur_mod;
    size_t i = 0;
    for (auto& elem : elems) {
        assert(decl);

        if (elem.id.name[0] == '_')
            binder.error(elem.id.loc, "identifiers beginning with '_' cannot be referenced");
        else if (elems.front().is_wildcard()) {
            if (i == 0) {
                binder.error(elem.loc, "wildcards cannot appear at the start of a path!");
                return;
            }
        }

        i++;

        // Bind the type arguments of each element
        for (auto& arg : elem.args)
            binder.bind(*arg);
    }
}

// Filter --------------------------------------------------------------------------

void Filter::bind(NameBinder& binder) {
    if (expr) binder.bind(*expr);
}

// Attributes ----------------------------------------------------------------------

void Attr::bind(NameBinder&) {
    // Do nothing
}

void PathAttr::bind(NameBinder& binder) {
    binder.bind(path);
}

void NamedAttr::bind(NameBinder& binder) {
    for (auto& arg : args)
        binder.bind(*arg);
}

// Types ---------------------------------------------------------------------------

void PrimType::bind(NameBinder&) {}

void TupleType::bind(NameBinder& binder) {
    for (auto& arg : args) binder.bind(*arg);
}

void ArrayType::bind(NameBinder& binder) {
    binder.bind(*elem);
}

void SizedArrayType::bind(NameBinder& binder) {
    binder.bind(*elem);
    if (std::holds_alternative<ast::Path>(size))
        binder.bind(std::get<ast::Path>(size));
}

void FnType::bind(NameBinder& binder) {
    binder.bind(*from);
    if (to) binder.bind(*to);
}

void PtrType::bind(NameBinder& binder) {
    binder.bind(*pointee);
}

void TypeApp::bind(NameBinder& binder) {
    binder.bind(path);
}

void NoCodomType::bind(NameBinder&) {}

void ErrorType::bind(NameBinder&) {}

// Statements ----------------------------------------------------------------------

void LetStmt::bind(NameBinder& binder) {
    if (init) binder.bind(*init);
    binder.bind(*ptrn);
}

void RecDeclsStmt::bind(NameBinder& binder) {
    for (auto& decl : decls) {
        decl->enclosing_stmt = this;
        binder.bind_head(*decl);
    }
    for (auto& decl : decls) {
        binder.bind(*decl);
    }
}

void ExprStmt::bind(NameBinder& binder) {
    binder.bind(*expr);
}

// Expressions ---------------------------------------------------------------------

void TypedExpr::bind(NameBinder& binder) {
    binder.bind(*expr);
    binder.bind(*type);
}

void PathExpr::bind(NameBinder& binder) {
    binder.bind(path);
}

void LiteralExpr::bind(NameBinder&) {}

void FieldExpr::bind(NameBinder& binder) {
    binder.bind(*expr);
}

void RecordExpr::bind(NameBinder& binder) {
    if (expr)
        binder.bind(*expr);
    else
        binder.bind(*path);
    for (auto& field : fields) binder.bind(*field);
}

void TupleExpr::bind(NameBinder& binder) {
    for (auto& arg : args) binder.bind(*arg);
}

void ArrayExpr::bind(NameBinder& binder) {
    for (auto& elem : elems) binder.bind(*elem);
}

void RepeatArrayExpr::bind(NameBinder& binder) {
    binder.bind(*elem);
    if (std::holds_alternative<ast::Path>(size))
        binder.bind(std::get<ast::Path>(size));
}

void FnExpr::bind(NameBinder& binder, bool in_for_loop) {
    binder.push_scope();
    if (param)    binder.bind(*param);
    if (ret_type) binder.bind(*ret_type);
    if (filter)   binder.bind(*filter);
    binder.push_scope();
    // Do not rebind the current `return` to this function
    // for anonymous functions introduced as for loop bodies.
    ast::FnExpr* old_fn = binder.cur_fn;
    if (!in_for_loop) binder.cur_fn = this;
    binder.bind(*body);
    binder.cur_fn = old_fn;
    binder.pop_scope();
    binder.pop_scope();
}

void FnExpr::bind(NameBinder& binder) {
    bind(binder, false);
}

void BlockExpr::bind(NameBinder& binder) {
    binder.push_scope();
    for (auto& stmt : stmts) binder.bind(*stmt);
    binder.pop_scope();
}

void CallExpr::bind(NameBinder& binder) {
    binder.bind(*callee);
    binder.bind(*arg);
}

void UnaryExpr::bind(NameBinder& binder) {
    symbol_table = binder.current_scope();
    binder.bind(*arg);
}

void BinaryExpr::bind(NameBinder& binder) {
    symbol_table = binder.current_scope();
    binder.bind(*left);
    binder.bind(*right);
}

void ProjExpr::bind(NameBinder& binder) {
    binder.bind(*expr);
    // Cannot bind field yet, need type inference
}

void IfExpr::bind(NameBinder& binder) {
    binder.push_scope();
    if (cond)
        binder.bind(*cond);
    else {
        binder.bind(*ptrn);
        binder.bind(*expr);
    }
    binder.bind(*if_true);
    binder.pop_scope();
    if (if_false) binder.bind(*if_false);
}

void CaseExpr::bind(NameBinder& binder) {
    binder.push_scope();
    binder.bind(*ptrn);
    binder.bind(*expr);
    binder.pop_scope();
}

void MatchExpr::bind(NameBinder& binder) {
    binder.bind(*arg);
    for (auto& case_ : cases)
        binder.bind(*case_);
}

void WhileExpr::bind(NameBinder& binder) {
    binder.push_scope();
    if (cond)
        binder.bind(*cond);
    else {
        binder.bind(*ptrn);
        binder.bind(*expr);
    }
    auto old_loop = binder.cur_loop;
    binder.cur_loop = this;
    binder.bind(*body);
    binder.cur_loop = old_loop;
    binder.pop_scope();
}

void ForExpr::bind(NameBinder& binder) {
    // The call expression looks like:
    // iterate(|i| { ... })(...)
    // continue() and break() should only be available to the lambda
    binder.bind(*generator);
    auto old_loop = binder.cur_loop;
    binder.cur_loop = this;
    auto loop_body = &*body;
    if (loop_body->attrs)
        loop_body->attrs->bind(binder);
    loop_body->bind(binder, true);
    binder.cur_loop = old_loop;
    binder.bind(*generator_args);
}

void BreakExpr::bind(NameBinder& binder) {
    loop = binder.cur_loop;
    if (!loop)
        binder.error(loc, "use of '{}' outside of a loop", *this->as<Node>());
}

void ContinueExpr::bind(NameBinder& binder) {
    loop = binder.cur_loop;
    if (!loop)
        binder.error(loc, "use of '{}' outside of a loop", *this->as<Node>());
}

void ReturnExpr::bind(NameBinder& binder) {
    fn = binder.cur_fn;
    if (!fn)
        binder.error(loc, "use of '{}' outside of a function", *this->as<Node>());
}

void FilterExpr::bind(NameBinder& binder) {
    binder.bind(*filter);
    binder.bind(*expr);
}

void CastExpr::bind(NameBinder& binder) {
    binder.bind(*expr);
    binder.bind(*type);
}

void ImplicitCastExpr::bind(NameBinder&) {}

void AsmExpr::bind(NameBinder& binder) {
    for (auto& in : ins)
        binder.bind(*in.expr);
    for (auto& out : outs)
        binder.bind(*out.expr);
}

void ErrorExpr::bind(NameBinder&) {}

// Patterns ------------------------------------------------------------------------

void TypedPtrn::bind(NameBinder& binder) {
    if (ptrn) binder.bind(*ptrn);
    binder.bind(*type);
}

void IdPtrn::bind(NameBinder& binder) {
    binder.bind(*decl);
    if (sub_ptrn)
        binder.bind(*sub_ptrn);
}

void LiteralPtrn::bind(NameBinder&) {}

void FieldPtrn::bind(NameBinder& binder) {
    if (ptrn) binder.bind(*ptrn);
}

void RecordPtrn::bind(NameBinder& binder) {
    binder.bind(path);
    for (auto& field : fields) binder.bind(*field);
}

void CtorPtrn::bind(NameBinder& binder) {
    binder.bind(path);
    if (arg) binder.bind(*arg);
}

void TuplePtrn::bind(NameBinder& binder) {
    for (auto& arg : args) binder.bind(*arg);
}

void ArrayPtrn::bind(NameBinder& binder) {
    for (auto& elem : elems) binder.bind(*elem);
}

void ErrorPtrn::bind(NameBinder&) {}

// Declarations --------------------------------------------------------------------

void TypeParam::bind(NameBinder& binder) {
    binder.insert_symbol(*this);
}

void ModParam::bind(NameBinder& binder) {
    signature.bind(binder);
    binder.insert_symbol(*this);
}

void PolyParamList::bind(NameBinder& binder) {
    for (auto& param : params) binder.bind(*param);
}

void PtrnDecl::bind(NameBinder& binder) {
    binder.insert_symbol(*this);
}

void StaticDecl::bind_head(NameBinder& binder) {
    auto pre_symbol = binder.find_symbol(this->id.name);
    if (pre_symbol) {
        auto pre_decl = pre_symbol->decl;

        if(!pre_decl->isa<StaticDecl>()) {
            binder.error(loc, "identifier '{}' already declared", this->id.name);
            binder.note(pre_decl->loc, "previously declared here");
            return;
        }
        auto pre_static = pre_decl->as<StaticDecl>();

        if (init) {
            if(pre_static->init) {
                binder.error(loc, "overwriting init of '{}'", this->id.name);
                binder.note(pre_decl->loc, "previously declared here");
            }

            binder.remove_symbol(this->id.name);

            this->others.push_back(pre_static);
        } else {
            pre_static->others.push_back(this);

            return;
        }
    }

    binder.insert_symbol(*this);
}

void StaticDecl::bind(NameBinder& binder) {
    if (type) binder.bind(*type);
    if (init) binder.bind(*init);
}

void FnDecl::bind_head(NameBinder& binder) {
    fn->decl = this;
    if (this->attrs && this->attrs->find("intern")) {
        auto shadow = binder.find_symbol(this->id.name);
        if (shadow) {
            auto shadow_decl = shadow->decl->as<FnDecl>();
            if (shadow_decl->fn->body)
                return;
            else
                binder.remove_symbol(this->id.name);
        }
    }
    binder.insert_symbol(*this);
}

void FnDecl::bind(NameBinder& binder) {
    binder.push_scope();
    if (poly_params)
        binder.bind(*poly_params);

    if (fn->body)
        binder.bind(*fn);
    else {
        binder.bind(*fn->param);
        if (fn->ret_type)
            binder.bind(*fn->ret_type);
    }
    binder.pop_scope();
}

void FieldDecl::bind(NameBinder& binder) {
    binder.bind(*type);
    if (init)
        binder.bind(*init);
}

void StructDecl::bind_head(NameBinder& binder) {
    binder.insert_symbol(*this);
}

void StructDecl::bind(NameBinder& binder) {
    binder.push_scope();
    if (poly_params) binder.bind(*poly_params);
    for (auto& field : fields) {
        field->parent = this;
        binder.bind(*field);
    }
    binder.pop_scope();
}

void OptionDecl::bind(NameBinder& binder) {
    if (param) binder.bind(*param);
    else {
        for (auto& field : fields) {
            field->parent = this;
            binder.bind(*field);
        }
    }
    binder.insert_symbol(*this);
}

void EnumDecl::bind_head(NameBinder& binder) {
    binder.insert_symbol(*this);
}

void EnumDecl::bind(NameBinder& binder) {
    binder.push_scope();
    if (poly_params) binder.bind(*poly_params);
    size_t i = 0;
    for (auto& option : options) {
        option->parent = this;
        option->index = i++;
        binder.bind(*option);
    }
    binder.pop_scope();
}

void TypeDecl::bind_head(NameBinder& binder) {
    binder.insert_symbol(*this);
}

void ExtTypeDecl::bind_head(NameBinder& binder) {
    binder.insert_symbol(*this);
}

void TypeDecl::bind(NameBinder& binder) {
    binder.push_scope();
    if (poly_params) binder.bind(*poly_params);
    if (aliased_type) binder.bind(*aliased_type);
    binder.pop_scope();
}

void ExtTypeDecl::bind(NameBinder& binder) {
    binder.push_scope();
    //if (type_params) binder.bind(*type_params);
    for (auto& arg : args_) {
        if (auto t = std::get_if<Ptr<Type>>(&arg))
            binder.bind(**t);
        else if (auto e = std::get_if<Ptr<Expr>>(&arg))
            binder.bind(**e);
        else
            assert(false);
    }
    binder.pop_scope();
}

void Signature::bind(NameBinder& binder) {
    path.bind(binder);
}

void SignaturesList::bind(NameBinder& binder) {
    for (auto& sig : signatures) {
        binder.bind(*sig);
    }
}

bool fqn_match(const ModDecl* super, std::string_view name, Array<std::string> path) {
    ArrayRef<std::string> path_ref = path;
    if (path_ref.back() != name)
        return false;
    path_ref = path_ref.skip_back();

    while (!path_ref.empty()) {
        if (super->id.name == "")
            return false;
        if (path_ref.back() != super->id.name)
            return false;
        super = super->super;
        path_ref = path_ref.skip_back();
    }

    return super->id.name == "";
}

void ModDecl::bind_head(NameBinder& binder) {
    if (id.name != "")
        binder.insert_symbol(*this);

#define MATCH_OVERLOAD(op_tag, op_name, op_trait, op) \
    else if (fqn_match(binder.cur_mod, id.name, { "core", "ops", #op_name})) \
        binder.core_declarations.op_trait = this;
    if (false) {}
    OVERLOADS(MATCH_OVERLOAD)
#undef MATCH_OVERLOAD
}

void ModDecl::bind(NameBinder& binder) {
    binder.push_scope();
    if (poly_params) binder.bind(*poly_params);
    if (implements)
        implements->bind(binder);

    // Symbols defined outside the module are not visible inside it.
    // except for the scope in which type_params live!
    std::vector<std::shared_ptr<SymbolTable>> old_scopes;
    old_scopes.push_back(binder.scopes_.back());
    std::swap(binder.scopes_, old_scopes);
    auto old_mod = binder.cur_mod;
    binder.cur_mod = this;
    binder.push_scope();
    for (auto& decl : decls) { decl->enclosing_module = this; binder.bind_head(*decl); }
    for (auto& decl : decls) binder.bind(*decl);
    std::swap(binder.scopes_, old_scopes);
    //std::swap(binder.scopes_.back(), old_scopes.back());
    binder.cur_mod = old_mod;
    binder.pop_scope();
}

std::optional<NamedDecl*> ModDecl::find_member(const std::string_view& name) const {
    for (const auto& decl : decls) {
        if (auto named = decl->isa<NamedDecl>())
            if (named->id.name == name)
                return std::make_optional(named);
    }
    return std::nullopt;
}

std::optional<OptionDecl*> EnumDecl::find_member(const std::string_view& name) const {
    for (const auto& decl : options) {
        if (decl->id.name == name)
            return std::make_optional(&*decl);
    }
    return std::nullopt;
}

const NamedDecl* look_in_mod(const ModDecl* mod, const std::string name) {
    const NamedDecl* next = nullptr;
    for (auto& decl : mod->decls) {
        if (auto named_decl = decl->isa<NamedDecl>()) {
            if (named_decl->id.name == name) {
                next = named_decl;
                break;
            }
        }
    }
    return next;
}

const ModDecl* find_mod_decl(NameBinder& binder, const ModDecl* cur, const Loc& loc, ArrayRef<const Path::Elem> elems) {
    const ModDecl* mod = nullptr;

    Symbol* s = binder.find_symbol(elems.front().id.name);
    if (s) {
        mod = s->decl->isa<ModDecl>();
        if (auto mod_param = s->decl->isa<ModParam>()) {
            mod = find_mod_decl(binder, cur->super, loc, mod_param->signature.elems);
            // Symbol* mod_s = binder.find_symbol(mod_param.)
        }
        if (!mod) {
            binder.error(loc, "{} should be a module for wildcard imports", *s->decl);
            return nullptr;
        }
        elems = elems.skip_front();
    } else {
        mod = cur;
    }

    while (!elems.empty()) {
        const Decl* next = look_in_mod(mod, elems.front().id.name);
        if (!next) {
            binder.error(elems.front().loc, "cannot find declaration '{}' in {}", elems.front().id.name, *mod);
            return nullptr;
        } else {
            mod = next->isa<ModDecl>();
            if (!mod) {
                binder.error(loc, "{} should be a module for wildcard imports", *next);
                return nullptr;
            }
            elems = elems.skip_front();
        }
    }

    return mod;
}

void UseDecl::bind_head(NameBinder& binder) {
    if (id.name != "")
        binder.insert_symbol(*this);
    else if (path.elems.back().id.name == "*") {
        auto ref = ArrayRef<Path::Elem>(path.elems);
        auto mod_decl = find_mod_decl(binder, binder.cur_mod, loc, ref.skip_back());
        if (mod_decl) {
            for (auto& decl : mod_decl->decls) {
                if (auto named_decl = decl->isa<NamedDecl>()) {
                    std::vector<Path::Elem> member_path_elements;
                    for (auto& elem : path.elems) {
                        assert(elem.args.empty());
                        auto nelem = Path::Elem(elem.loc, std::move(Identifier(elem.id)), std::move(PtrVector<Type>()));
                        member_path_elements.emplace_back(std::move(nelem));
                    }
                    member_path_elements.back().id.name = named_decl->id.name;
                    Path member_path(path.loc, true, std::move(member_path_elements));
                    Identifier nid = named_decl->id;
                    wildcard_imports.push_back(binder.arena_.make_ptr<UseDecl>(loc, std::move(member_path), std::move(nid)));
                    wildcard_imports.back()->enclosing_module = enclosing_module;
                    wildcard_imports.back()->bind_head(binder);
                }
            }
        }
    } else
        binder.insert_symbol(*this, path.elems.back().id.name);
}

void UseDecl::bind(NameBinder& binder) {
    binder.bind(path);

    for (auto& m : wildcard_imports) {
        m->bind(binder);
    }
}

void ErrorDecl::bind(NameBinder&) {}

} // namespace ast

} // namespace artic
