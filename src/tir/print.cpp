#include "artic/tir/print.h"
#include "artic/tir/type.h"
#include "artic/tir/value.h"
#include "artic/tir/signature.h"
#include "artic/tir/module.h"

#include "artic/log.h"

namespace artic {

namespace tir {

std::string Printer::unique_name(const Node& node) {
    auto prefix = "!";
    if (artic::isa<const TypeVar*>(&node))
        prefix = "^";
    if (artic::isa<const ModVar*>(&node))
        prefix = "$";
    if (artic::isa<const CtorVar*>(&node))
        prefix = "@";
    if (artic::isa<const ValueVar*>(&node))
        prefix = "%";
    if (artic::isa<const SigVar*>(&node))
        prefix = "*";
    if (auto var = artic::isa<const Var*>(&node); var && var->id)
        return prefix + var->id->name + "_" + std::to_string(node.gid);
    return prefix + std::to_string(node.gid);
}

void Printer::insert(const Node& node, std::string str) {
    named[&node] = str;
}

void Printer::print(const Node& node, bool print_inline) {
    // if (print_inline || node.is_var()) {
    //     node.print(*this);
    //     return;
    // }

    if (print_inline) {
        push();
        node.print(*this);
        auto s = pop();
        top().concat(s);
        return;
    }

    auto found = named.find(&node);
    if (found != named.end()) {
        top() << found->second;
        return;
    }

    std::string node_name = unique_name(node);
    insert(node, node_name);

    int old_depth = depth;
    depth++;
    const Node* n = &node;
    if (max_depth == 0 || depth <= max_depth) {
        auto was_var = artic::isa<const Var*>(n);
        push();
        while (true) {
            n->print(*this);

            if (auto var = artic::isa<const Var*>(n); var && resolve_unbound_vars && var->binder) {
                n = var->binder->lookup_var_single(var);
                if (n) {
                    top() << " :=> ";
                    continue;
                }
            }
            break;
        }
        // if (!was_var)
        //     top() << node_name << " = ";
        auto popped = pop();
        top() << popped;
        // base << endl();
        // top() << node_name;
    } else {
        top() << node_name;
    }
    depth = old_depth;
}

void Printer::print(const Root& root) {
    print(*root.root_module, true);
}

void Printer::push() {
    stack.push(std::make_unique<Scope>(*this));
}

std::string Printer::pop() {
    std::string s = stack.top()->os.str();
    stack.pop();
    return s;
}

artic::Printer& Printer::top() {
    return stack.empty() ? base : stack.top()->p;
}

template <typename L, typename S, typename F>
void print_list(artic::Printer& p, const S& sep, const L& list, F f) {
    for (auto it = list.begin(); it != list.end(); ++it) {
        f(*it);
        if (std::next(it) != list.end()) p << sep;
    }
}

template <typename E>
void print_parens(artic::Printer& p, const E& e) {
    if (e->is_tuple()) {
        p << e;
    } else {
        p << '(' << *e << ')';
    }
}

void PrimType::print(Printer& p) const {
    p << log::keyword_style(ast::PrimType::tag_to_string(tag));
}

void TupleType::print(Printer& p) const {
    p << '(';
    print_list(p.top(), ", ", args, [&] (auto& a) {
        p.print(*a);
    });
    p << ')';
}

void SizedArrayType::print(Printer& p) const {
    if (is_simd)
        p << log::keyword_style("simd");
    p << '[';
    p.print(*elem);
    p << " * " << size << ']';
}

void UnsizedArrayType::print(Printer& p) const {
    p << '[';
    p.print(*elem);
    p << ']';
}

void PtrType::print(Printer& p) const {
    p << '&';
    if (is_mut)
        p << log::keyword_style("mut") << ' ';
    if (addr_space != 0)
        p << log::keyword_style("addrspace") << '(' << addr_space << ')';
    p << '(';
    p.print(*pointee);
    p << ')';
}

void RefType::print(Printer& p) const {
    if (is_mut)
        p << "mutable ";
    p << "reference to ";
    p.print(*pointee);
}

void FnType::print(Printer& p) const {
    p << log::keyword_style("fn") << ' ';
    p << '(';
    p.print(*dom);
    p << ')';
    p << " -> ";
    p.print(*codom);
}

void BottomType::print(Printer& p) const {
    p << log::keyword_style("bottom");
}

void TopType::print(Printer& p) const {
    p << log::keyword_style("top");
}

void NoRetType::print(Printer& p) const {
    p << '!';
}

void TypeError::print(Printer& p) const {
    p << log::error_style("<invalid type>");
}

void SigError::print(Printer& p) const {
    p << log::error_style("<invalid signature>");
}

void TypeVar::print(Printer& p) const {
    p << p.unique_name(*this);
}

void TypeVar::print_head(Printer& p) const {
    p << log::keyword_style("type") << ' ' << log::keyword_style("var") << " ";
    p << p.unique_name(*this);
}

void StructType::print(Printer& p) const {
    p << log::keyword_style("struct");
    p << " {" << p.indent() << p.endl();
    for (size_t i = 0; i < member_count(); i++) {
        p << member_name(i) << ": ";
        p.print(*member_type(i));
        if (i + 1 < member_count())
            p << p.endl();
    }
    p << p.unindent() << p.endl() << "}";
}

void EnumType::print(Printer& p) const {
    p << log::keyword_style("enum");
    p << " {" << p.indent() << p.endl();
    for (size_t i = 0; i < member_count(); i++) {
        p << member_name(i) << ": ";
        p.print(*member_type(i));
        if (i + 1 < member_count())
            p << p.endl();
    }
    p << p.unindent() << p.endl() << "}";
}

void ExtType::print(Printer& p) const {
    p << log::keyword_style("ext_type");
    p << " {" << p.indent() << p.endl();
    for (size_t i = 0; i < args.size(); i++) {
        p.print(*args[i]);
        if (i + 1 < args.size())
            p << ", ";
    }
    p << p.unindent() << p.endl() << "}";
}

void App::print(Printer& p) const {
    p << log::keyword_style("app") << " ";
    p.print(*applicand_);
    p << "[";
    print_list(p.top(), ", ", args, [&] (auto& s) { p.print(*s); });
    p << "]";
}

void Key::print(Printer& p) const {
    p << "'" + name + "'";
}

void CtorVar::print(Printer& p) const {
    p << p.unique_name(*this);
}

void ModVar::print(Printer& p) const {
    p << p.unique_name(*this);
}

void ModVar::print_head(Printer& p) const {
    if (is_impl_param)
        p << log::keyword_style("impl") << " ";
    p << log::keyword_style("mod") << ' ' << log::keyword_style("var") << " ";
    p << p.unique_name(*this);
    p << " : ";
    p.print(*signature());
}

void SigVar::print_head(Printer& p) const {
    p << log::keyword_style("sig") << ' ' << log::keyword_style("var") << " ";
    p << p.unique_name(*this);
}

void LetRec::print(Printer& p) const {
    p << log::keyword_style("let rec") << " {" << p.indent() << p.endl();
    for (auto [var, val] : vars) {
        p.insert(*var, p.unique_name(*var));
    }
    size_t i = 0;
    for (auto [var, val] : vars) {
        var->print_head(p);
        p << " = ";
        if (val)
            p.print(*val, true);
        else
            p << "<undefined>";
        if (++i < vars.size())
            p << p.endl();
    }
    p << p.unindent() << p.endl() << "} " << log::keyword_style("in") << " ";
    p.print(*body(), true);
}

void Module::print(Printer& p) const {
    p << log::keyword_style("mod") << " {" << p.indent() << p.endl();
    size_t i = 0;
    for (auto [key, val] : decls) {
        p.print(*key, true);
        p << " = ";
        p.print(*val);
        if (++i < decls.size())
            p << p.endl();
    }
    p << p.unindent() << p.endl() << "}";
}

void Constructor::print(Printer& p) const {
    if (transparent)
        p << log::keyword_style("transparent") << " ";
    p << log::keyword_style("ctor") << "(";
    print_list(p.top(), ", ", params, [&] (auto& s) {
        s->print_head(p);
    });
    p << ") = ";
    if (body_) {
        p.print(*body_, true);
    }
    else
        p << "<unfinished>";
}

void ModCtor::print(Printer& p) const {
    p << log::keyword_style("mod") << " ";
    Constructor::print(p);
}

void TypeCtor::print(Printer& p) const {
    p << log::keyword_style("type") << " ";
    Constructor::print(p);
}

void ValueCtor::print(Printer& p) const {
    p << log::keyword_style("val") << " ";
    Constructor::print(p);
}

void ConstructorConstructor::print(Printer& p) const {
    p << log::keyword_style("ctor") << " ";
    Constructor::print(p);
}

void ModApp::print(Printer& p) const {
    p << log::keyword_style("mod") << " ";
    App::print(p);
}

void TypeApp::print(Printer& p) const {
    p << log::keyword_style("type") << " ";
    App::print(p);
}

void ValueApp::print(Printer& p) const {
    p << log::keyword_style("val") << " ";
    App::print(p);
}

void ValueSignature::print(Printer& p) const {
    p << log::keyword_style("sig") << " ";
    p << log::keyword_style("val");
    p << " : ";
    p.print(*value_type);
}

void TypeSignature::print(Printer& p) const {
    p << log::keyword_style("sig") << " ";
    p << log::keyword_style("type");
    if (type) {
        p << " : ";
        p.print(*type);
    }
}

void ModSignature::print(Printer& p) const {
    p << log::keyword_style("sig") << " ";
    if (nominal)
        p << log::keyword_style("nominal") << " ";
    p << log::keyword_style("mod");
    if (!implements.empty()) {
        p << " : ";
        size_t i = 0;
        for (auto impl : implements) {
            p.print(*impl);
            if (i++ + 1 < implements.size())
                p << ", ";
        }
    }
    p << " {" << p.indent() << p.endl();
    size_t i = 0;
    for (auto [key, sub_signature] : elems) {
        p.print(*key, true);
        p << " = ";
        if (sub_signature)
            p.print(*sub_signature);
        else
            p << "<unfinished>";
        p << ";";
        if (i++ + 1 < elems.size())
            p << p.endl();
    }
    p << p.unindent() << p.endl() << "}";
}

void CtorSignature::print(Printer& p) const {
    p << log::keyword_style("sig") << " ";p << log::keyword_style("ctor") << "(";
    print_list(p.top(), ", ", dom, [&] (auto& s) {
        kind2str(s);
    });
    p << ") -> ";
    if (auto kind = std::get_if<NodeKind>(&codom))
        p << kind2str(*kind);
    else
        p.print(*std::get<const SigVar*>(codom));
    //p.print(*codom);
}

void SignatureConstructor::print(Printer& p) const {
    p << log::keyword_style("sig") << " ";
    Constructor::print(p);
}

void IncompleteSignature::print(Printer& p) const {
    p << log::keyword_style("sig incomplete") << " ";
    p.print(*ctor);
}

void SigApp::print(Printer& p) const {
    p << log::keyword_style("sig") << " ";
    App::print(p);
}

void ModAccess::print(Printer& p) const {
    p.print(*mod);
    p << " :: ";
    p.print(*key, true);
}

void ModError::print(Printer& p) const {
    p << log::error_style("<invalid module>");
}

void GlobalVariable::print(Printer& p) const {
    p << log::keyword_style("global_variable");
    if (is_mut)
        p << ' ' << log::keyword_style("mut");
    p << '[';
    p.print(*allocated_type);
    p << ']';
    p << '(';
    if (init)
        p.print(*as_value(*init), true);
    p << ')';
}

void LocalVariable::print(Printer& p) const {
    p << log::keyword_style("local_variable");
    p << '[';
    p.print(*allocated_type);
    p << ']';
    p << '(';
    p << ')';
}

void Function::print(Printer& p) const {
    p << log::keyword_style("fn");
    p << "(";
    p.print(*param);
    p << ": ";
    p.print(*param->type());
    p << ")" << " -> ";
    p.print(*type());
    p << " {" << p.indent() << p.endl();
    if (linkage) {
        p << log::keyword_style("linkage") << " = " << "{" << p.indent();
        if (linkage->is_external)
            p  << p.endl() << log::keyword_style("external");
        p  << p.endl() << log::keyword_style("symbol") << " = " << "'" << log::literal_style(linkage->symbol) << "'";
        p  << p.endl() << log::keyword_style("cc") << " = " << log::keyword_style(cc2str(linkage->cc));
        // TODO: print intrinsic here in the future
        p << p.unindent() << p.endl() << "}" << p.endl();
    }
    if (filter_) {
        p << log::keyword_style("filter") << " = ";
        p.print(*as_value(*filter_), true);
    }
    if (body_) {
        p << log::keyword_style("body") << " = ";
        p.print(*as_value(*body_), true);
    }
    p << p.unindent() << p.endl() << "}" << p.endl();
}

void Unit::print(Printer& p) const {
    p << log::keyword_style("unit");
}

void ErrorValue::print(Printer& p) const {
    p << log::keyword_style("<error value>");
}

void ValueVar::print(Printer& p) const {
    p << p.unique_name(*this);
}

void Var::print(Printer& p) const {
    p << p.unique_name(*this);
}

void ValueVar::print_head(Printer& p) const {
    p << log::keyword_style("val") << ' ' << log::keyword_style("var") << " ";
    p << p.unique_name(*this);
    p << " : ";
    p.print(*type());
}

void CtorVar::print_head(Printer& p) const {
    p << log::keyword_style("ctor") << ' ' << log::keyword_style("var") << " ";
    p << p.unique_name(*this);
    p << " : ";
    p.print(*ctor_sig);
}

void Call::print(Printer& p) const {
    p.print(*callee);
    p << '(';
    p.print(*arg);
    p << ')';
}

void ImplicitCast::print(Printer& p) const {
    p << log::keyword_style("implicit_cast");
    p << '[';
    p.print(*dst);
    p << ']';
    p << '(';
    p.print(*src);
    p << ')';
}

void Cast::print(Printer& p) const {
    p << log::keyword_style("cast");
    p << '[';
    p.print(*dst);
    p << ']';
    p << '(';
    p.print(*src);
    p << ')';
}

void TypedLiteral::print(Printer& p) const {
    p << log::keyword_style("typed_literal");
    p << '[';
    p.print(*type());
    p << ']';
    p << '(';
    p << std::showpoint << log::literal_style(value);
    p << ')';
}

void Undef::print(Printer& p) const {
    p << log::keyword_style("undef");
    p << '[';
    p.print(*type());
    p << ']';
    p << '(';
    p << ')';
}

void Agg::print(Printer& p) const {
    p << log::keyword_style("agg") << '[';
    p.print(*type(), true);
    p << "]";

    p << '(';
    print_list(p.top(), ", ", args, [&] (auto& a) {
        p.print(*a, true);
    });
    p << ')';
}

void Repeat::print(Printer& p) const {
    p << log::keyword_style("repeat") << '[';
    p.print(*type(), true);
    p << "]";
    p << '(';
    p.print(*elem, true);
    p << ')';
}

void Extract::print(Printer& p) const {
    p << log::keyword_style("extract");
    p << '(';
    p.print(*src);
    p << ", ";
    p.print(*idx);
    p << ')';
}

void Insert::print(Printer& p) const {
    p << log::keyword_style("insert");
    p << '(';
    p.print(*src);
    p << ", ";
    p.print(*idx);
    p << ", ";
    p.print(*elem);
    p << ')';
}

void Variant::print(Printer& p) const {
    p << log::keyword_style("variant") << '[';
    p.print(*type(), true);
    p << ", " << index;
    p << "]";
    p << '(';
    p.print(*elem, true);
    p << ')';
}

void VariantIndex::print(Printer& p) const {
    p << log::keyword_style("variant_index");
    p << '(';
    p.print(*src);
    p << ')';
}

void VariantExtract::print(Printer& p) const {
    p << log::keyword_style("variant_extract");
    p << '(';
    p.print(*src);
    p << ", " << index;
    p << ')';
}

void Proj::print(Printer& p) const {
    p << log::keyword_style("proj");
    p << '(';
    p.print(*src);
    p << ", ";
    p.print(*idx);
    p << ')';
}

void Seq::print(Printer& p) const {
    p << log::keyword_style("seq") << " {" << p.indent() << p.endl();
    for (size_t i = 0; i < evaluate.size(); i++) {
        auto bind = evaluate[i];
        p << log::keyword_style("let") << ' ';
        p.print(*bind.var, true);
        p << ": ";
        p.print(*bind.var->type());
        p.insert(*bind.var, p.unique_name(*bind.var));
        p << " = ";
        p.print(*bind.value, true);
        p << ';' << p.endl();
    }
    p.print(*as_value(yield), !artic::isa<const ValueVar*>(as_value(yield)));
    p << p.unindent() << p.endl() << '}';
}

void UnOp::print(Printer& p) const {
    p << log::keyword_style(ast::UnaryExpr::tag_to_string(tag));
    p.print(*arg);
}

void BinOp::print(Printer& p) const {
    p.print(*lhs);
    p << log::keyword_style(ast::BinaryExpr::tag_to_string(tag));
    p.print(*rhs);
}

void MemOp::print(Printer& p) const {
    p << log::keyword_style(memop_tag_names[static_cast<int>(tag)]) << " ";
    p.print(*ptr);
    if (!ops.empty()) {
        p << " (";
        for (size_t i = 0; i < ops.size(); i++) {
            p.print(*ops[i]);
            if (i + 1 < ops.size()) {
                p << ", ";
            }
        }
        p << ")";
    }
}

void Builtin::print(Printer& p) const {
    p << log::keyword_style("builtin") << " \"" << tag_name(tag) << "\" (";
    print_list(p.top(), ", ", args, [&] (auto& a) {
        p.print(*a, true);
    });
    p << ")";
}

void MathOp::print(Printer& p) const {
    p << log::keyword_style("mathop") << " " << tag << " (";
    print_list(p.top(), ", ", args, [&] (auto& a) {
        p.print(*a, true);
    });
    p << ")";
}

void Asm::print(Printer& p) const {
    p << log::keyword_style("asm") << '(' << p.indent() << p.endl()
      << '\"' << src << '\"' << p.endl();
    auto print_constr = [&] (auto& constr) {
        p << '\"' << constr.name << "\"(";
        constr.expr->print(p);
        p << ')';
    };
    auto print_clob = [&] (auto& clob) { p << '\"' << clob << '\"'; };
    auto print_opt = print_clob;
    p << ": ";
    print_list(p.top(), ", ", outs, print_constr);
    p << ": ";
    print_list(p.top(), ", ", ins, print_constr);
    p << ": ";
    print_list(p.top(), ", ", clobs, print_clob);
    p << ": ";
    print_list(p.top(), ", ", opts, print_opt);
    p << ")" << p.unindent();
}

void Block::print(Printer& p) const {
    p << log::keyword_style("block") << " {" << p.indent() << p.endl();
    p.print(*as_value(expr));
    p << p.unindent() << p.endl() << "}";
}

void Branch::print(Printer& p) const {
    p << log::keyword_style("if") << " (";
    p.print(*cond);
    p << ") ";
    p.print(*true_branch, true);
    p << " " << log::keyword_style("else") << " ";
    p.print(*else_branch, true);
}

void Match::Ptrn::print(Printer& p) const {
    p << log::keyword_style("ptrn");
    if (variant_index) {
        p << " " << log::keyword_style("variant_index") << "(" << *variant_index << ")";
    } else if (elem_ptrns) {
        p << " " << log::keyword_style("elems") << '(';
        for (size_t i = 0; i < elem_ptrns->size(); i++) {
            auto [idx, elem_ptrn] = (*elem_ptrns)[i];
            p << log::keyword_style("at_idx") << "[" << idx << "] = ";
            elem_ptrn->print(p);
            if (i + 1 < elem_ptrns->size())
                p << ", ";
        }
        p << ")";
    } else  if (literal) {
        p << " " << log::keyword_style("literal") << "(" << *literal << ")";
    } else {
        p << " " << log::keyword_style("trivial");
    }
    if (sub_ptrn) {
        p << ' ' << log::keyword_style("sub") << ' ';
        sub_ptrn->print(p);
    }
}

void Match::print(Printer& p) const {
    p << log::keyword_style("match") << ' ';
    p.print(*value);
    p << " { " << p.indent() << p.endl();
    for (size_t i = 0; i < cases.size(); i++) {
        auto& cas = cases[i];
        p << log::keyword_style("case") << ' ';
        cas.ptrn->print(p);
        p << " => ";
        p.print(*cas.branch, true);
        if (i + 1 < cases.size())
            p << p.endl();
    }
    p << p.unindent() << p.endl() << '}';
}

void Switch::print(Printer& p) const {
    p << log::keyword_style("switch") << ' ';
    p.print(*value);
    p << " { " << p.indent() << p.endl();
    for (size_t i = 0; i < cases.size(); i++) {
        auto& cas = cases[i];
        p << log::keyword_style("case") << ' ';
        cas.value->print(p);
        p << " => ";
        p.print(*cas.branch, true);
        if (i + 1 < cases.size())
            p << p.endl();
        else if (default_case) {
            p << p.endl();
            p << log::keyword_style("default") << " => ";
            p.print(*default_case, true);
        }
    }
    p << p.unindent() << p.endl() << '}';
}

void Control::print(Printer& p) const {
    p << log::keyword_style("control") << ' ';
    p.print(*body, true);
}

log::Output& operator << (log::Output& out, const Node& node) {
    artic::Printer p(out);
    Printer tp(p, 1);
    tp.print(node);
    return out;
}

void Node::dump() const {
    artic::Printer p(log::out);
    Printer tp(p, 1, false);
    tp.print(*this);
    p << '\n';
}

void Node::dump_def() const {
    artic::Printer p(log::out);
    Printer tp(p, 1, true);
    tp.print(*this);
    p << '\n';
}

void Node::dump_deep(int depth) const {
    artic::Printer p(log::out);
    Printer tp(p, depth, true);
    tp.print(*this);
    p << '\n';
}

void Node::dump_fvs() const {
    artic::Printer p(log::out);
    Printer tp(p, 1);
    int i = 1;
    auto fvs = free_variables();
    for (auto fv : fvs) {
        tp.print(*fv);
        if (i++ < fvs.size()) {
            p << ", ";
        }
    }
    p << '\n';
}

void dump_fvs(Node::FVSet& set) {
    artic::Printer p(log::out);
    Printer tp(p, 1);
    for (auto fv : set)
        tp.print(*fv);
    p << '\n';
}

void dump_type_bounds(TypeVarMap<TypeBounds>& bounds) {
    artic::Printer p(log::out);
    Printer tp(p, 100);
    int i = 1;
    for (auto [var, var_bounds] : bounds) {
        tp.print(*var);
        p << " bounds are [";
        tp.print(*var_bounds.lower);
        p << ", ";
        tp.print(*var_bounds.upper);
        p << "]";
        p << "\n";
    }
}

const tir::Node* as_node(const tir::TypeVar* type) {
    return dynamic_cast<const tir::Node*>(type);
}

}

}
