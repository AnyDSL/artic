#include <algorithm>

#include "artic/check.h"

#include "artic/ast.h"
#include "artic/tir/builder.h"
#include "artic/tir/scope.h"
#include "artic/tir/module.h"
#include "artic/tir/inspect.h"
#include "artic/tir/unify.h"

#include "artic/overloads.h"

namespace artic {

std::unique_ptr<Root> TypeChecker::run(ast::ModDecl& module) {
    root = std::make_unique<Root>();
    LetRecBuilder builder(*root);
    root_builder = &builder;
    auto mod = infer_mod_decl(module);
    if (errors > 0)
        return nullptr;
    auto mod_expr= builder.finish_module(mod->as<ModVar>());
    for (auto nt : nominal_types_) {
        if (auto struct_type = match_type_var<tir::StructType>(*nt->binder, nt)) {
            if (!nt->Type::is_sized(*nt->binder))
                unsized_type(struct_type->decl->loc, nt);
        }
        if (auto enum_type = match_type_var<tir::EnumType>(*nt->binder, nt)) {
            if (!nt->Type::is_sized(*nt->binder))
                unsized_type(enum_type->decl->loc, nt);
        }
    }
    root->root_module = as_mod(mod_expr);
    return std::move(root);
}

bool TypeChecker::enter_decl(const ast::Decl* decl) {
    auto [_, success] = decls_.emplace(decl);
    if (!success) {
        error(decl->loc, "cannot infer type for recursive declaration");
        return false;
    }
    return true;
}

void TypeChecker::exit_decl(const ast::Decl* decl) {
    decls_.erase(decl);
}

/*Scope& TypeChecker::scope() {
    if (current_builder_)
        return current_builder_->scope;
    assert(false);
}

Builder& TypeChecker::builder() {
    if (current_builder_)
        return *current_builder_;
    assert(false);
}

ExprBuilder& TypeChecker::expr_builder() {
    return *builder().as<ExprBuilder>();
}

LetRecBuilder& TypeChecker::let_rec_builder() {
    return *builder().as<LetRecBuilder>();
}*/

const Match::Ptrn* TypeChecker::convert_ptrn(Builder& builder, const ast::Ptrn& ptrn) {
    assert(ptrn.type && "ptrn must be inferred first");
    if (auto tuple_ptrn = ptrn.isa<ast::TuplePtrn>()) {
        std::vector<std::tuple<size_t, const Match::Ptrn*>> elem_ptrns;
        for (int i = 0; i < tuple_ptrn->args.size(); ++i) {
            elem_ptrns.emplace_back(i, convert_ptrn(builder, *tuple_ptrn->args[i]));
        }
        return builder.unsafe().compound_match_ptrn(ptrn.type, elem_ptrns, nullptr);
    } else if (auto array_ptrn = ptrn.isa<ast::ArrayPtrn>()) {
        std::vector<std::tuple<size_t, const Match::Ptrn*>> elem_ptrns;
        for (size_t i = 0; i < array_ptrn->elems.size(); ++i) {
            elem_ptrns.emplace_back(i, convert_ptrn(builder, *array_ptrn->elems[i]));
        }
        return builder.unsafe().compound_match_ptrn(ptrn.type, elem_ptrns, nullptr);
    } else if (auto record_ptrn = ptrn.isa<ast::RecordPtrn>()) {
        std::vector<std::tuple<size_t, const Match::Ptrn*>> elem_ptrns;
        for (size_t i = 0; i < record_ptrn->fields.size(); ++i) {
            if (record_ptrn->fields[i]->is_etc())
                continue;
            elem_ptrns.emplace_back(record_ptrn->fields[i]->index, convert_ptrn(builder, *record_ptrn->fields[i]));
        }
        auto match_ptrn = builder.unsafe().compound_match_ptrn(ptrn.type, elem_ptrns, nullptr);
        if (record_ptrn->variant_index) {
            match_ptrn = builder.unsafe().variant_match_ptrn(ptrn.type, *record_ptrn->variant_index, match_ptrn);
        }
        return match_ptrn;
    } else if (auto ctor_ptrn = ptrn.isa<ast::CtorPtrn>()) {
        auto match_ptrn = ctor_ptrn->arg ? convert_ptrn(builder, *ctor_ptrn->arg) : builder.unsafe().trivial_match_ptrn(ptrn.type);
        if (ctor_ptrn->variant_index) {
            match_ptrn = builder.unsafe().variant_match_ptrn(ptrn.type, *ctor_ptrn->variant_index, match_ptrn);
        }
        return match_ptrn;
    } else if (auto field_ptrn = ptrn.isa<ast::FieldPtrn>()) {
        //auto idx = builder().typed_literal(Literal(uint64_t(field_ptrn->index)), builder().prim_type(ast::PrimType::U64));
        return convert_ptrn(builder, *field_ptrn->ptrn);
    } else if (auto id_ptrn = ptrn.isa<ast::IdPtrn>()) {
        // bind the sub-pattern to the _original_ (non-ref) value
        if (id_ptrn->sub_ptrn)
            return convert_ptrn(builder, *id_ptrn->sub_ptrn);
        // otherwise this is a trivial pattern
        return builder.unsafe().trivial_match_ptrn(ptrn.type);
    } else if (auto typed_ptrn = ptrn.isa<ast::TypedPtrn>()) {
        if (typed_ptrn->ptrn)
            return convert_ptrn(builder, *typed_ptrn->ptrn);
        return builder.unsafe().trivial_match_ptrn(ptrn.type);
    } else if (auto literal_ptrn = ptrn.isa<ast::LiteralPtrn>()) {
        return builder.unsafe().literal_match_ptrn(ptrn.type, literal_ptrn->lit, nullptr);
    } else {
        assert(false && "TODO");
    }
}

void TypeChecker::bind_ptrn_params(Builder& b, ExprBuilder& eb, ast::Ptrn& ptrn, const ValueVar* value, bool alloc_mut) {
    if (auto tuple_ptrn = ptrn.isa<ast::TuplePtrn>()) {
        for (int i = 0; i < tuple_ptrn->args.size(); ++i) {
            auto idx = b.typed_literal(Literal(uint64_t(i)), b.prim_type(ast::PrimType::U64));
            bind_ptrn_params(b, eb, *tuple_ptrn->args[i], eb.extract(ptrn.loc, value, idx), alloc_mut);
        }
    } else if (auto array_ptrn = ptrn.isa<ast::ArrayPtrn>()) {
        for (size_t i = 0; i < array_ptrn->elems.size(); ++i) {
            auto idx = b.typed_literal(Literal(uint64_t(i)), b.prim_type(ast::PrimType::U64));
            bind_ptrn_params(b, eb, *array_ptrn->elems[i], eb.extract(ptrn.loc, value, idx), alloc_mut);
        }
    } else if (auto record_ptrn = ptrn.isa<ast::RecordPtrn>()) {
        if (record_ptrn->variant_index) {
            value = eb.variant_extract(ptrn.loc, value, *record_ptrn->variant_index);
        }
        for (size_t i = 0; i < record_ptrn->fields.size(); ++i) {
            if (record_ptrn->fields[i]->is_etc())
                continue;
            auto idx = b.typed_literal(Literal(uint64_t(record_ptrn->fields[i]->index)), b.prim_type(ast::PrimType::U64));
            bind_ptrn_params(b, eb, *record_ptrn->fields[i], eb.extract(ptrn.loc, value, idx), alloc_mut);
        }
    } else if (auto ctor_ptrn = ptrn.isa<ast::CtorPtrn>()) {
        if (ctor_ptrn->variant_index) {
            value = eb.variant_extract(ptrn.loc, value, *ctor_ptrn->variant_index);
        }
        if (ctor_ptrn->arg) bind_ptrn_params(b, eb, *ctor_ptrn->arg, value, alloc_mut);
    } else if (auto field_ptrn = ptrn.isa<ast::FieldPtrn>()) {
        bind_ptrn_params(b, eb, *field_ptrn->ptrn, value, alloc_mut);
    } else if (auto id_ptrn = ptrn.isa<ast::IdPtrn>()) {
        auto orignal_value = value;
        if (id_ptrn->decl->is_mut && alloc_mut) {
            auto alloc = eb.local_variable(ptrn.loc, value->type());
            eb.binop(ptrn.loc, ast::BinaryExpr::Tag::Eq, alloc, value);
            value = alloc;
        }
        // bodies and filters need the param deconstructed twice, in different places
        auto old_type = infer_ptrn_decl(b.enclosing_let_rec(), *id_ptrn->decl)->type();
        id_ptrn->decl->var = nullptr;
        eb.bind(check_ptrn_decl(b.enclosing_let_rec(), *id_ptrn->decl, old_type), value);
        // bind the sub-pattern to the _original_ (non-ref) value
        if (id_ptrn->sub_ptrn)
            bind_ptrn_params(b, eb, *id_ptrn->sub_ptrn, orignal_value, alloc_mut);
    } else if (auto typed_ptrn = ptrn.isa<ast::TypedPtrn>()) {
        if (typed_ptrn->ptrn)
            bind_ptrn_params(b, eb, *typed_ptrn->ptrn, value, alloc_mut);
    } else if (ptrn.isa<ast::LiteralPtrn>()) {

    } else {
        assert(false && "TODO");
    }
}

ValueExpr TypeChecker::build_fn_body(Builder& fn_builder, const ValueVar* param, ast::FnExpr& fn, const tir::TypeVar* codom) {
    auto build_body = [&](ExprBuilder& expr_builder) -> const ValueVar* {
        if (codom)
            return coerce(expr_builder, &*fn.body, codom);
        else
            return deref(expr_builder, fn.body);
    };

    if (codom) {
        return yield_expr_scope(fn_builder, fn.loc, [&](auto& eb) -> ValueExpr {
            bind_ptrn_params(fn_builder, eb, *fn.param, param);
            auto yield_fn_type = fn_builder.fn_type(codom, fn_builder.no_ret_type());
            auto yield_param = fn_builder.value_var(ast::Identifier { fn.loc, "ret" }, yield_fn_type);
            fn.return_ = yield_param;
            auto control_fn = build_fn(eb, fn.body->loc, yield_param, [&](auto& ctrl_builder) -> ValueExpr {
                return yield_expr_scope(ctrl_builder, fn.body->loc, [&](auto& eb2) -> ValueExpr {
                    auto ret_value = build_body(eb2);
                    return eb2.call(fn.body->loc, yield_param, ret_value);
                });
            });
            return eb.control(fn.body->loc, control_fn);
        });
    } else
        return yield_expr_scope(fn_builder, fn.loc, [&](auto& eb) -> ValueExpr {
            bind_ptrn_params(fn_builder, eb, *fn.param, param);
            return build_body(eb);
        });
}

const ValueVar* TypeChecker::build_if(ExprBuilder& expr_builder, const ast::IfExpr& expr, const IfBuilderFn& f) {
    auto& b = expr_builder.enclosing_let_rec();
    //auto yield_fn_type = b.fn_type(yield_type, b.no_ret_type());
    auto yield_fn_type = b.type_var(ast::Identifier { expr.loc, "if_yield_t" });
    b.reserve_bind(yield_fn_type);

    auto yield_param = b.value_var(ast::Identifier { expr.loc, "if_yield" }, yield_fn_type);
    auto control_fn = build_fn(expr_builder, expr.loc, yield_param, [&](auto& ctrl_fn_builder) -> ValueExpr {
        AbstractBuilder true_fn_builder(ctrl_fn_builder, "if_true_abs");
        auto true_param = ctrl_fn_builder.value_var(std::nullopt, b.unit_type());
        true_fn_builder.register_var(true_param);
        ExprBuilder true_builder = ExprBuilder(true_fn_builder, expr.if_true->loc, "if_true_expr");

        AbstractBuilder else_fn_builder(ctrl_fn_builder, "if_else_abs");
        auto else_param = ctrl_fn_builder.value_var(std::nullopt, b.unit_type());
        else_fn_builder.register_var(else_param);
        ExprBuilder else_builder = ExprBuilder(else_fn_builder, expr.if_false ? expr.if_false->loc : expr.loc,"if_else_expr");

        SetTypeFn set_type = [&](const TypeVar* yield_type) -> void {
            b.bind(yield_fn_type, b.fn_type(yield_type, b.no_ret_type()));
        };

        f(set_type, true_builder, else_builder);

        return with_expr_scope(ctrl_fn_builder, expr.loc, [&](ExprBuilder& ctrl_expr_builder) -> ValueExpr {
            ValueExpr true_body = true_builder.finish(expr.if_true->loc, true_builder.call(expr.if_true->loc, yield_param, expr.if_true->value));
            const Function* true_fn = b.unsafe().function(expr.if_true->loc, true_param, true_fn_builder.scope, as_value(true_body)->type(), nullptr);
            true_fn->set_body(true_fn_builder, true_body);

            ValueExpr else_body;
            if (expr.if_false)
                else_body = else_builder.finish(expr.if_false->loc, else_builder.call(expr.if_false->loc, yield_param, expr.if_false->value));
            else
                else_body = else_builder.finish(expr.loc, else_builder.call(expr.loc, yield_param, b.unit()));
            const Function* else_fn = b.unsafe().function(else_builder.expr_loc, else_param, else_fn_builder.scope, as_value(else_body)->type(), nullptr);
            else_fn->set_body(else_fn_builder, else_body);

            if (expr.ptrn) {
                std::vector<Match::Case> cases;
                cases.push_back(Match::Case {
                    .ptrn = convert_ptrn(b, *expr.ptrn),
                    .branch = true_fn,
                });
                cases.push_back(Match::Case {
                    .ptrn = b.unsafe().trivial_match_ptrn(expr.expr->value->type()),
                    .branch = else_fn,
                });
                return ctrl_expr_builder.finish_match(expr.loc, expr.expr->value, std::move(cases));
            }

            return ctrl_expr_builder.finish_branch(expr.loc, expr.cond->value, true_fn, else_fn);
        });
    });
    return expr_builder.control(expr.loc, control_fn);
}

const ValueVar* TypeChecker::build_loop(ExprBuilder& expr_builder, ast::LoopExpr& loop, const std::string& loop_name, const LoopBuilderFn& loop_builder) {
    auto& b = expr_builder.enclosing_let_rec();

    auto outer_control_fn = build_fn(expr_builder, loop.loc, [&](auto& outer_ctrl_builder, auto& send_param) -> ValueExpr {
        auto body_type_var = b.type_var(ast::Identifier { loop.loc, loop_name + "_body_t" });
        b.reserve_bind(body_type_var);

        //auto outer_yield_type = b.fn_type(b.unit_type(), builder().no_ret_type());
        auto outer_yield_type = b.fn_type(body_type_var, b.no_ret_type());
        auto outer_yield_param = b.value_var(ast::Identifier { loop.loc, loop_name + "_break" }, outer_yield_type);
        send_param(outer_yield_param);
        loop.break_ = outer_yield_param;

        BuildInnerLoopFn make_inner = [&](Builder& inner_builder, const TypeVar* loop_param_t, InnerLoopBuilderFn inner_body_f) {
            // auto head_fn_type = b.fn_type(loop_param_t, builder().no_ret_type());
            // auto head_fn_var = b.value_var(ast::Identifier { loop.loc, loop_name + "_head" }, head_fn_type);
            auto loop_param = inner_builder.value_var(ast::Identifier { loop.loc, loop_name + "_iter_param" }, loop_param_t);
            return build_fn(inner_builder, loop.loc, loop_param, [&](auto& inner_loop_fn_builder) -> ValueExpr {
                auto inner_control_fn = build_fn(inner_loop_fn_builder, loop.loc, [&](auto& inner_ctrl_builder, auto& send_param) -> ValueExpr {
                    auto body_codom_type_var = b.type_var(ast::Identifier { loop.loc, loop_name + "_body_codom_t" });
                    b.reserve_bind(body_codom_type_var);
                    auto inner_yield_type = b.fn_type(body_codom_type_var,  b.no_ret_type());
                    auto inner_yield_param = b.value_var(ast::Identifier { loop.loc, loop_name + "_continue" }, inner_yield_type);
                    send_param(inner_yield_param);
                    loop.continue_ = inner_yield_param;

                    const tir::Type* received_type = nullptr;
                    auto receive_type = [&](const tir::Type* t) {
                        assert(!received_type);
                        received_type = t;
                        b.bind(body_codom_type_var, t);
                    };
                    return inner_body_f(inner_ctrl_builder, receive_type, inner_yield_param, loop_param);
                    //const ValueVar* inner_body = inner_body_f(receive_type, loop_param);
                    //assert(received_type);
                    //return expr_builder().call(inner_yield_param, inner_body);
                });

                return yield_expr_scope(inner_loop_fn_builder, loop.loc, [&](ExprBuilder& expr_builder) -> ValueExpr {
                    auto inner_control = expr_builder.control(loop.loc, inner_control_fn);
                    return inner_control;
                    //return builder().unsafe().call(head_fn_var, builder().unit());
                });
            });
            // rec_builder.bind(head_fn_var, head_fn);
            // return head_fn_var;
        };

        const tir::Type* received_type = nullptr;
        auto receive_type = [&](const tir::Type* t) {
            assert(!received_type);
            received_type = t;
            b.bind(body_type_var, t);
        };
        auto outer_body = loop_builder(outer_ctrl_builder, receive_type, make_inner);
        assert(received_type);
        //b.enclosing_let_rec().bind(body_type_var, outer_body->type());
        //return rec_builder.finish_value(outer_body);
        return outer_body;
    });

    return expr_builder.control(loop.loc, outer_control_fn);
}

void TypeChecker::infer_fn_attrs(const ast::FnDecl* fn_decl, const Function* fn, Builder& fn_builder) {
    if (!fn_decl->attrs)
        return;
    check_attrs(*fn_decl->attrs, std::array<AttrCase, 2> {
        AttrCase { "export", [&](ast::NamedAttr& export_attr) -> void {
            FunctionLinkage linkage {
                .symbol = fn_decl->id.name,
                .is_external = true
            };
            auto fn_type = match_type_var<tir::FnType>(fn->scope, resolve_value_var(fn->scope, fn_decl->var->as<ValueVar>())->type());
            if (!fn_type)
                error(fn_decl->loc, "polymorphic functions cannot be exported");
            // else if (fn_type->Type::order(scope()) > 1)
            //     error(fn_decl->loc, "higher-order functions cannot be exported");
            else if (!fn_decl->fn->body)
                error(fn_decl->loc, "exported functions must have a body");
            else
                check_attrs(export_attr, std::array<AttrCase, 1> { AttrCase { "name", AttrCase::String, [&](ast::LiteralAttr& name_attr) {
                    linkage.symbol = name_attr.lit.as_string();
                }}});
            fn->linkage = linkage;
        }},
        AttrCase { "import", [&](ast::NamedAttr& import_attr) -> void {
            if (fn_decl->fn->body) {
                error(fn_decl->loc, "imported functions cannot have a body");
                // don't bother diagnosing further, avoids setting body twice
                return;
            }
            std::optional<FunctionLinkage> linkage = FunctionLinkage {
                .symbol = fn_decl->id.name,
            };
            check_attrs(import_attr, std::array<AttrCase, 2> {
                AttrCase { "name", AttrCase::String, [&](auto& name_attr) {
                    linkage->symbol = name_attr.lit.as_string();
                }},
                AttrCase { "cc", AttrCase::String, [&](auto& cc_attr) {
                    const auto& cc = cc_attr.lit.as_string();
                    const ArticCC* found = nullptr;
                    for (auto& acc : recognized_ccs) {
                        if (acc.name == cc) {
                            found = &acc;
                            break;
                        }
                    }
                    if (found) {
                        auto [thorin_cc, should_export, _] = *found;
                        linkage->cc = thorin_cc;
                        linkage->is_external |= should_export;
                    } else if (cc == "builtin") {
                        // builtin functions are actually not external at all
                        const auto builtin_name = linkage->symbol;
                        linkage = std::nullopt;
                        static const std::unordered_map<std::string, std::tuple<size_t, thorin::MathOpTag>> math_ops = {
                            { "fabs",     {1, thorin::MathOpTag::MathOp_fabs }},
                            { "copysign", {2, thorin::MathOpTag::MathOp_copysign }},
                            { "round",    {1, thorin::MathOpTag::MathOp_round }},
                            { "ceil",     {1, thorin::MathOpTag::MathOp_ceil }},
                            { "floor",    {1, thorin::MathOpTag::MathOp_floor }},
                            { "fmin",     {2, thorin::MathOpTag::MathOp_fmin }},
                            { "fmax",     {2, thorin::MathOpTag::MathOp_fmax }},
                            { "cos",      {1, thorin::MathOpTag::MathOp_cos }},
                            { "sin",      {1, thorin::MathOpTag::MathOp_sin }},
                            { "tan",      {1, thorin::MathOpTag::MathOp_tan }},
                            { "acos",     {1, thorin::MathOpTag::MathOp_acos }},
                            { "asin",     {1, thorin::MathOpTag::MathOp_asin }},
                            { "atan",     {1, thorin::MathOpTag::MathOp_atan }},
                            { "atan2",    {2, thorin::MathOpTag::MathOp_atan2 }},
                            { "sqrt",     {1, thorin::MathOpTag::MathOp_sqrt }},
                            { "cbrt",     {1, thorin::MathOpTag::MathOp_cbrt }},
                            { "pow",      {2, thorin::MathOpTag::MathOp_pow }},
                            { "exp",      {1, thorin::MathOpTag::MathOp_exp }},
                            { "exp2",     {1, thorin::MathOpTag::MathOp_exp2 }},
                            { "log",      {1, thorin::MathOpTag::MathOp_log }},
                            { "log2",     {1, thorin::MathOpTag::MathOp_log2 }},
                            { "log10",    {1, thorin::MathOpTag::MathOp_log10 }},
                        };
                        auto found_mathop = math_ops.find(builtin_name);
                        if (found_mathop != math_ops.end()) {
                            auto [count, op] = found_mathop->second;
                            fn->set_body(fn_builder, yield_expr_scope(fn_builder, fn->loc, [&](ExprBuilder& expr_builder) {
                                Array<const ValueVar*> args(count);
                                if (count == 1)
                                    args[0] = fn->param;
                                else {
                                    for (size_t i = 0; i < count; i++) {
                                        auto idx = expr_builder.typed_literal(artic::Literal(uint64_t(i)), expr_builder.prim_type(ast::PrimType::Tag::I32));
                                        args[i] = expr_builder.extract(fn->loc, fn->param, idx);
                                    }
                                }
                                return expr_builder.mathop(fn->loc, op, args);
                            }));
                            return;
                        }
                        for (int t = 0; t <= int(Builtin::Tag::Max); t++) {
                            auto tag = Builtin::Tag(t);
                            if (Builtin::tag_name(tag) == builtin_name) {
                                fn->set_body(fn_builder, yield_expr_scope(fn_builder, fn->loc, [&](ExprBuilder& expr_builder) {
                                    Array<const Var*> args = { fn->param };
                                    if (tag == Builtin::Tag::SizeOf || tag == Builtin::Tag::AlignOf)
                                        args = { fn_decl->poly_params->params[0]->var };
                                    if (tag == Builtin::Tag::BitCast)
                                        args = { fn_decl->poly_params->params[0]->var, fn->param };
                                    if (tag == Builtin::Tag::Select || tag == Builtin::Tag::Insert) {
                                        args = {
                                            expr_builder.extract(fn_decl->loc, fn->param, expr_builder.typed_literal(Literal(uint64_t(0)), expr_builder.prim_type(ast::PrimType::I32)) ),
                                            expr_builder.extract(fn_decl->loc, fn->param, expr_builder.typed_literal(Literal(uint64_t(1)), expr_builder.prim_type(ast::PrimType::I32)) ),
                                            expr_builder.extract(fn_decl->loc, fn->param, expr_builder.typed_literal(Literal(uint64_t(2)), expr_builder.prim_type(ast::PrimType::I32)) ),
                                        };
                                    }
                                    if (tag == Builtin::Tag::Compare) {
                                        auto tt = match_type_var<tir::TupleType>(expr_builder.scope, fn->param->type());
                                        assert(tt && tt->args.size() == 2 && tt->args[0] == tt->args[1]);
                                        auto ptr_t = match_type_var<PtrType>(expr_builder.scope, tt->args[0]);
                                        args = { ptr_t->pointee };
                                        auto f = expr_builder.builtin(fn_decl->loc, tag, args);
                                        return expr_builder.call(fn_decl->loc, f, fn->param);
                                    }
                                    return expr_builder.builtin(fn_decl->loc, tag, args);
                                }));
                                return;
                            }
                        }
                        if (builtin_name == "undef") {
                            fn->set_body(fn_builder, fn_builder.undef(fn_decl->poly_params->params[0]->var->as<TypeVar>()));
                            return;
                        }
                        error(fn_decl->loc, "unsupported built-in function");
                    } else
                        error(cc_attr.loc, "invalid calling convention '{}'", cc);
                }},
            });
            if (linkage)
                fn->linkage = linkage;
            /*{
                auto name = fn_decl->id.name;
                if (auto name_attr = import_attr.find("name"))
                    name = name_attr->as<ast::LiteralAttr>()->lit.as_string();
                if (auto cc_attr = import_attr.find("cc")) {
                    auto& cc = cc_attr->as<ast::LiteralAttr>()->lit.as_string();
                    if (cc == "builtin") {
                        static const std::unordered_set<std::string> builtins = {
                            "alignof", "bitcast", "insert", "select", "sizeof", "undef", "compare",
                            "fabs", "copysign", "signbit",
                            "round", "ceil", "floor",
                            "fmin", "fmax",
                            "cos", "sin", "tan",
                            "acos", "asin", "atan", "atan2",
                            "sqrt", "cbrt",
                            "pow", "exp", "exp2",
                            "log", "log2", "log10",
                            "isnan", "isfinite"
                        };
                        if (builtins.count(name) == 0)
                            error(fn_decl->loc, "unsupported built-in function");
                    } else if (cc != "C" && cc != "device" && cc != "thorin")
                        error(cc_attr->loc, "invalid calling convention '{}'", cc);
                }
            }
            if (fn_decl->fn->body)
                error(fn_decl->loc, "imported functions cannot have a body");*/
        }}
    });
}

void TypeChecker::infer_global_attrs(const ast::StaticDecl* decl, const GlobalVariable* fn) {
    if (!decl->attrs)
        return;
    check_attrs(*decl->attrs, std::array<AttrCase, 1> {
        AttrCase { "import", [&](ast::NamedAttr& import_attr) -> void {
            if (!decl->is_top_level)
                error(import_attr.loc, "attribute '{}' is only valid for top level declarations", import_attr.name);
            fn->linkage = GlobalVarLinkage {
                .symbol = decl->id.name,
                .is_external = true,
            };
            check_attrs(import_attr, std::array<AttrCase, 1> {
                AttrCase { "name", AttrCase::String, [&](ast::LiteralAttr& name_attr) -> void {
                    fn->linkage->symbol = name_attr.lit.as_string();
                }}
            });
        }},
    });
}

ValueExpr TypeChecker::build_fn_filter(Builder& builder, const ValueVar* param, ast::FnExpr& fn) {
    return yield_expr_scope(builder, fn.filter->loc, [&](auto& expr_builder) {
        bind_ptrn_params(builder, expr_builder, *fn.param, param, false);
        return check_filter(expr_builder, *fn.filter);
    });
}

const ValueVar* TypeChecker::build_block(ExprBuilder& expr_builder, ast::BlockExpr& expr, const TypeVar* expected, size_t start) {
    auto& b = expr_builder.enclosing_let_rec();
    return expr_builder.block(expr.loc, yield_expr_scope(expr_builder, expr.loc, [&](auto& expr_b) -> ValueExpr {
            for (size_t i = start; i < expr.stmts.size(); i++) {
                bool last_expected = false;
                if (i == expr.stmts.size() - 1 && expected && !expr.last_semi)
                    last_expected = true;
                if (auto rec_stmt = expr.stmts[i]->isa<ast::RecDeclsStmt>()) {
                    // oh that's weird
                    LetRecBuilder let_rec_builder(expr_b, "block_inline_mod");
                    rec_stmt->builder = &let_rec_builder;
                    // switch back to expression mode
                    ValueExpr tail = yield_expr_scope(let_rec_builder, expr.loc, [&](auto& internal_expr_builder) -> ValueExpr {
                        return build_block(internal_expr_builder, expr, expected, i + 1);
                    });
                    // Wrap the let rec in the expr
                    return let_rec_builder.finish_value(tail);
                } else {
                    if (last_expected)
                        check_stmt(expr_b, *expr.stmts[i], expected);
                    else
                        infer_stmt(expr_b, *expr.stmts[i]);
                }
            }

            // expr.last_semi ? infer_value(*expr.stmts.back()) : check_value(*expr.stmts.back(), expected);
            check_block(expr.loc, expr.stmts, expr.last_semi);
            if (expr.last_semi && expected && !is_unit_type(expected)) {
                incompatible_type(expr.loc, "block expression terminated by semicolon", expected);
                note("removing the last semicolon may solve this issue");
                return b.error_value();
            }

            // if the block ends with `;`, make sure we yield a tuple to make the whole thing type as ()
            if (expr.last_semi)
                return b.unit();
            return infer_stmt(expr_b, *expr.stmts.back());
        })
    );
}

ValueExpr TypeChecker::with_expr_scope(Builder& b, NominalLoc loc, const std::function<ValueExpr(ExprBuilder&)>& f) {
    ExprBuilder builder(b, loc, "expr_scope");
    return f(builder);
}

ValueExpr TypeChecker::yield_expr_scope(Builder& b, NominalLoc loc, const std::function<ValueExpr (ExprBuilder&)>& f) {
    ExprBuilder builder(b, loc, "expr_scope");
    return builder.finish(loc, f(builder));
}

const Function* TypeChecker::build_fn(Builder& b, NominalLoc loc, const std::function<ValueExpr(AbstractBuilder&, const std::function<void(const ValueVar*)>&)>& f) {
    AbstractBuilder fn_builder(b, "fn_abs");
    const ValueVar* received_param = nullptr;
    auto receive_param = [&](const ValueVar* param) {
        fn_builder.register_var(param);
        assert(!received_param);
        received_param = param;
    };
    auto body = f(fn_builder, receive_param);
    assert(received_param);
    auto fn = b.unsafe().function(loc, received_param, fn_builder.scope, as_value(body)->type(), nullptr);
    fn->set_body(fn_builder, body);
    return fn;
}

const Function* TypeChecker::build_fn(Builder& b, NominalLoc loc, const ValueVar* param, const std::function<ValueExpr(AbstractBuilder&)>& f) {
    AbstractBuilder fn_builder(b, "fn_abs");
    fn_builder.register_var(param);
    auto body = f(fn_builder);
    auto fn = b.unsafe().function(loc, param, fn_builder.scope, as_value(body)->type(), nullptr);
    fn->set_body(fn_builder, body);
    return fn;
}

PolyParamsInfer::Frame::Frame(Builder& parent)
: abstract(parent, "poly_param_abs"), letrec(abstract, "poly_param_letrec") {}

std::vector<const Var*> PolyParamsInfer::as_args() const {
    std::vector<const Var*> args;
    for (auto& frame : frames) {
        for (auto param : frame->params) {
            args.push_back(param);
        }
    }
    return args;
}

const SigVar* PolyParamsInfer::build_ctor_signature(int start, NodeKind end) {
    const SigVar* sig = nullptr;
    for (int i = frames.size() - 1; i >= start; i--) {
        PolyParamsInfer::Frame& frame = *frames[i];
        Array<NodeKind> ctor_dom(frame.params.size());
        for (size_t j = 0; j < frame.params.size(); j++) {
            ctor_dom[j] = frame.params[j]->kind();
        }
        bool is_first = i == (frames.size() - 1);
        if (is_first)
            sig = base.ctor_signature(ctor_dom, end);
        else
            sig = base.ctor_signature(ctor_dom, sig);
    }
    return sig;
    // Array<NodeKind> ctor_dom(poly_params.size());
    // for (size_t i = 0; i < poly_params.size(); i++) {
    //     ctor_dom[i] = poly_params[i]->kind();
    //     poly_abs->register_var(poly_params[i]);
    // }
    // auto ctor_sig = parent_builder.ctor_signature(ctor_dom, is_sig ? NodeKind::Signature : NodeKind::Module);
}

const CtorVar* PolyParamsInfer::build_ctor_chain(NominalLoc loc, int idx, const CtorVar* ctor) {
    if (idx < 0) {
        assert(idx == -1);
        return ctor;
    }
    LetRecBuilder* prev = get_builder(idx - 1);
    Frame& frame = *frames[idx];
    CtorExpr expr = frame.letrec.finish_ctor(ctor);
    const CtorVar* ctor_ctor = prev->ctor_ctor(loc, frame.abstract.scope, false, frame.params, expr);
    return build_ctor_chain(loc, idx - 1, ctor_ctor);
}

const CtorVar* PolyParamsInfer::build_ctor(NominalLoc loc, const ModVar* mod) {
    LetRecBuilder* prev = get_builder(frames.size() - 2);
    Frame& frame = *frames.back();
    ModExpr expr = frames.back()->letrec.finish_module(mod);
    const CtorVar* mod_ctor = prev->mod_ctor(loc, frame.abstract.scope, frame.params, expr);
    return build_ctor_chain(loc, frames.size() - 2, mod_ctor);
}

const CtorVar* PolyParamsInfer::build_ctor(NominalLoc loc, const TypeVar* type, bool transparent) {
    LetRecBuilder* prev = get_builder(frames.size() - 2);
    Frame& frame = *frames.back();
    TypeExpr expr = frames.back()->letrec.finish_type(type);
    const CtorVar* mod_ctor = prev->type_ctor(loc, frame.abstract.scope, transparent, frame.params, expr);
    return build_ctor_chain(loc, frames.size() - 2, mod_ctor);
}

const CtorVar* PolyParamsInfer::build_ctor(NominalLoc loc, const SigVar* sig) {
    LetRecBuilder* prev = get_builder(frames.size() - 2);
    Frame& frame = *frames.back();
    SigExpr expr = frames.back()->letrec.finish_signature(sig);
    const CtorVar* mod_ctor = prev->sig_ctor(loc, frame.abstract.scope, frame.params, expr);
    return build_ctor_chain(loc, frames.size() - 2, mod_ctor);
}

const CtorVar* PolyParamsInfer::build_ctor(NominalLoc loc, const ValueVar* value) {
    LetRecBuilder* prev = get_builder(frames.size() - 2);
    Frame& frame = *frames.back();
    ValueExpr expr = frames.back()->letrec.finish_value(value);
    const CtorVar* mod_ctor = prev->value_ctor(loc, frame.abstract.scope, frame.params, expr);
    return build_ctor_chain(loc, frames.size() - 2, mod_ctor);
}

// Error messages ------------------------------------------------------------------

bool TypeChecker::should_report_error(const Type* type) {
    return !type->contains_type_error();
}

void TypeChecker::incompatible_types(const Loc& loc, const Type* type, const Type* expected, const std::string_view& what) {
    if (should_report_error(expected) && should_report_error(type))
        error(loc, "expected {} '{}', but got {} '{}'", what, *expected, what, *type);
}

void TypeChecker::incompatible_type(const Loc& loc, const std::string_view& msg, const Type* expected) {
    if (should_report_error(expected))
        error(loc, "expected type '{}', but got {}", *expected, msg);
}

void TypeChecker::type_expected(const Loc& loc, const artic::Type* type, const std::string_view& name) {
    if (should_report_error(type))
        error(loc, "expected {} type, but got '{}'", name, *type);
}

void TypeChecker::expected(const Loc& loc, const Node* n, const std::string_view& name) {
    //if (should_report_error(n))
        error(loc, "expected {}, but got '{}'", name, kind2str(n->kind()));
}

void TypeChecker::expected(const Loc& loc, const std::string_view& name) {
    error(loc, "expected {}", name);
}

void TypeChecker::unknown_member(const Loc& loc, const UserType* user_type, const std::string_view& member) {
    error(loc, "no member '{}' in '{}'", member, *user_type);
}

void TypeChecker::unknown_module_member(const Loc& loc, const ast::Path::Elem::Inferred& prev, const std::string_view& member) {
    if (prev.mod_decl && prev.mod_decl->id.name.empty())
        error(loc, "no member '{}' in top-level module", member);
    else if (prev.mod_decl)
        error(loc, "no member '{}' in '{}'", member, *prev.mod_decl);
    else
        error(loc, "no member '{}' in '{}'", member, *prev.var);
}

void TypeChecker::cannot_infer(const Loc& loc, const std::string_view& msg) {
    error(loc, "cannot infer type for {}", msg);
}

void TypeChecker::unreachable_code(const Loc& before, const Loc& first, const Loc& last) {
    error(Loc(first, last), "unreachable code");
    note(before, "after this statement");
}

void TypeChecker::mutable_expected(const Loc& loc) {
    error(loc, "mutable expression expected");
}

void TypeChecker::bad_arguments(const Loc& loc, const std::string_view& msg, size_t count, size_t expected) {
    error(loc, "expected {} argument(s) in {}, but got {}", expected, msg, count);
}

void TypeChecker::invalid_cast(const Loc& loc, const Type* type, const Type* expected) {
    if (should_report_error(type) && should_report_error(expected))
        error(loc, "invalid cast from '{}' to '{}'", *type, *expected);
}

void TypeChecker::invalid_simd(const Loc& loc, const Type* elem_type) {
    if (should_report_error(elem_type))
        error(loc, "expected primitive or pointer type for simd type component, but got '{}'", *elem_type);
}

void TypeChecker::invalid_ptrn(const Loc& loc, bool must_be_trivial) {
    if (must_be_trivial) {
        error(loc, "irrefutable (always matching) pattern expected");
        note("use '{}' or '{} {}' to match patterns that can fail",
            log::keyword_style("match"),
            log::keyword_style("if"),
            log::keyword_style("let"));
    } else {
        error(loc, "refutable pattern expected");
        note("use '{}' or '{}' to match patterns that always match",
            log::keyword_style("match"), log::keyword_style("let"));
    }
}

void TypeChecker::invalid_constraint(const Loc& loc, const TypeVar* var, const TypeVar* type_arg, const TypeVar* lower, const TypeVar* upper) {
    if (type_arg)
        error(loc, "invalid type argument '{}' for type variable '{}'", *type_arg, *var);
    else
        error(loc, "cannot infer type argument for type variable '{}'", *var);
    bool bound_left  = !match_type_var<BottomType>(*lower->binder, lower) && !match_type_var<TypeError>(*lower->binder, lower);
    bool bound_right = !match_type_var<TopType>(*upper->binder, upper);
    if (bound_left || bound_right) {
        if (bound_left && bound_right)
            note("type constraint '{} <: {} <: {}' is not satisfiable", *lower, *var, *upper);
        else {
            note(
                "type constraint '{} {} {}' is not satisfiable",
                *var, bound_left ? ">:" : "<:", *(bound_left ? lower : upper));
        }
    }
}

void TypeChecker::invalid_attr(const Loc& loc, const std::string_view& name) {
    error(loc, "invalid attribute '{}'", name);
}

void TypeChecker::unsized_type(const Loc& loc, const Type* type) {
    error(loc, "type '{}' is recursive and not sized", *type);
}

// Helpers -------------------------------------------------------------------------

const TypeVar* TypeChecker::expect(const Loc& loc, const TypeVar* type, const TypeVar* expected) {
    if (!is_subtype(type, expected)) {
        incompatible_types(loc, type, expected);
        return root_builder->type_error();
    }
    return type;
}

// const Type* TypeChecker::deref(Ptr<ast::Expr>& expr) {
//     assert(false && "TODO");
//     auto [ref_type, type] = remove_ref(infer(*expr));
//     if (ref_type)
//         expr = _arena.make_ptr<ast::ImplicitCastExpr>(expr->loc, std::move(expr), type);
//     return type;
// }

const ValueVar* TypeChecker::deref(ExprBuilder& expr_builder, Ptr<ast::Expr>& expr) {
    auto val = infer_expr(expr_builder, *expr);
    auto [ref_type, type] = remove_ref(expr_builder.scope, val->type());
    if (ref_type)
        expr->value = implicit_cast(expr_builder, expr->loc, val, type);
    return expr->value;
}

static bool is_unit(const ast::Expr* expr) {
    auto tuple_expr = expr->isa<ast::TupleExpr>();
    return tuple_expr && tuple_expr->args.empty();
}

const ValueVar* TypeChecker::coerce(ExprBuilder& expr_builder, ast::Expr* expr, const TypeVar* expected) {
    if (!expr->value)
        check_expr(expr_builder, *expr, expected);

    const ValueVar*& tir = expr->value;
    if (tir->type() != expected) {
        if (is_subtype(tir->type(), expected)) {
            tir = implicit_cast(expr_builder, expr->loc, tir, expected);
        } else {
            incompatible_types(expr->loc, tir->type(), expected);
            return expr_builder.error_value(expected);
        }
    }
    return tir;
}

const TypeVar* TypeChecker::try_coerce(ExprBuilder& expr_builder, const Scope& scope, Ptr<ast::Expr>& expr, const TypeVar* expected) {
    // The goal here is to make type argument inference a bit more clever for literals.
    // Consider:
    //
    //    fn foo[T](x: T, y: u64) = x;
    //    foo(1, 2)
    //
    // In this example, `foo(1, 2)` requires type argument synthesis, which would normally
    // force the arguments to be inferred first. This means that `(1, 2)` will type as
    // `(i32, i32)`, which is a problem since `foo` expects a `u64` as a second argument.
    // To solve that, we just enter the expression if it is a tuple, and coerce the elements
    // of a tuple to the element of the expected type (the domain of the forall) if it does
    // not contain type variables.
    if (auto tuple_type = match_type_var<tir::TupleType>(scope, expected)) {
        if (auto tuple_expr = expr->isa<ast::TupleExpr>();
            tuple_expr && tuple_type->args.size() == tuple_expr->args.size()) {
            SmallArray<const TypeVar*> arg_types(tuple_expr->args.size());
            for (size_t i = 0, n = tuple_expr->args.size(); i < n; ++i)
                arg_types[i] = try_coerce(expr_builder, scope, tuple_expr->args[i], tuple_type->args[i]);
            return infer_expr(expr_builder, *tuple_expr)->type();
            // return builder().tuple_type(arg_types);
        }
    }
    // If the expected type does not contain any type variable,
    // it is safe to coerce the expression to it.
    return expected->Type::variance(scope).empty() ? coerce(expr_builder, &*expr, expected)->type() : deref(expr_builder, expr)->type();
}

const TypeVar* TypeChecker::join(Builder& b, Ptr<ast::Expr>& left, Ptr<ast::Expr>& right, ExprBuilder& left_builder, ExprBuilder& right_builder) {
    auto left_type  = deref(left_builder, left)->type();
    auto right_type = deref(right_builder, right)->type();
    auto type_var = join_types(b, left_type, right_type);
    if (match_type_var<TopType>(b.scope, type_var)) {
        incompatible_types(right->loc, right_type, left_type);
        return b.type_error();
    }
    coerce(left_builder, &*left, type_var);
    coerce(right_builder, &*right, type_var);
    return type_var;
}

const Var* TypeChecker::maybe_polymorphic(LetRecBuilder& mod_builder, NominalLoc loc, bool transparent, const ast::Identifier& id, std::unique_ptr<PolyParamsInfer>& poly_params, NodeKind kind, const std::function<const Var*(LetRecBuilder&, const Var*&, const std::function<void(const Var*)>&)>& f) {
    LetRecBuilder* mb = &mod_builder;

    const Var* self = nullptr;
    if (poly_params) {
        // Array<NodeKind> ctor_dom(type_params->size());
        // for (size_t i = 0; i < type_params->size(); i++) {
        //     // ctor_dom[i] = Sig::from_node(mod_builder, (*type_params)[i], false);
        //     ctor_dom[i] = (*type_params)[i]->kind();
        // }
        // auto ctor_sig = mod_builder.ctor_signature(ctor_dom, kind);
        self = mod_builder.ctor_var(id, poly_params->build_ctor_signature(0, kind));
        mod_builder.tie_var(self);

        // AbstractBuilder ctor_builder(*mb, "poly_decl_abs");
        // LetRecBuilder ctor_body_builder(ctor_builder, "poly_decl_body");

        // for (auto p : *type_params) {
        //     assert(!p->binder);
        //     ctor_builder.register_var(p);
        // }

        mb = &poly_params->frames.back()->letrec;
        const Var* inner_var = nullptr;
        auto set_head = [&](const Var* v) {
            inner_var = v;
        };

        inner_var = f(*mb, self, set_head);
        if (auto type_var = inner_var->isa<TypeVar>()) {
            mod_builder.bind(self, poly_params->build_ctor(loc, type_var, transparent));
            //mod_builder.bind(self, mod_builder.type_ctor(ctor_builder.scope, transparent, *type_params, mb->finish_type(type_var)));
        } else if (auto value_var = inner_var->isa<ValueVar>()) {
            assert(!transparent);
            mod_builder.bind(self, poly_params->build_ctor(loc, value_var));
            // mod_builder.bind(self, mod_builder.value_ctor(ctor_builder.scope, *type_params, mb->finish_value(value_var)));
        } else if (auto mod_var = inner_var->isa<ModVar>())
            assert(false && "TODO");
            //mod_builder.bind(self, mod_builder.mod_ctor(ctor_builder->scope, *type_params, mb->finish_module(mod_var)));
        else
            assert(false);
    } else {
        auto set_head = [&](const Var* v) {
            self = v;
        };
        self = f(*mb, self, set_head);
    }

    return self;
}

static void check_kind(TypeChecker& checker, const ast::Node& src, const tir::Node* node, NodeKind expected_kind) {
    if (node->kind() != expected_kind) {
        // TODO: we might want modules to implicity "subkind" as types/values later ?
        checker.error(src.loc, "expected a {} but got a {}", kind2str(expected_kind), kind2str(node->kind()));
    }
}

const tir::Key* TypeChecker::infer_key(ast::NamedDecl& decl) {
    if (decl.key)
        return decl.key;
    assert(root_builder);
    decl.key = infer_key(decl.id);
    return decl.key;
}

const tir::Key* TypeChecker::infer_key(const ast::Identifier& id) {
    assert(id.name.size() > 0);
    return infer_key(id.name);
}

const tir::Key* TypeChecker::infer_key(const std::string& id) {
    return root_builder->unsafe().decl_key(id);
}

const tir::Var* TypeChecker::infer_mod_decl(ast::Decl& node) {
    if (node.var)
        return node.var;

    if (node.enclosing_module) {
        // this ensures lazily inferred decls are parented to the right module
        infer_mod_head(*node.enclosing_module);
        node.var = node.infer(*this, *node.enclosing_module->infer_decls_in_this_builder)->as<Var>();
    } else if (node.enclosing_stmt) {
        assert(node.enclosing_stmt->builder);
        node.var = node.infer(*this, *node.enclosing_stmt->builder)->as<Var>();
    } else if (auto mod_decl = node.isa<ast::ModDecl>(); mod_decl && !mod_decl->super) {
        node.var = node.infer(*this, *root_builder)->as<Var>();
    } else {
        assert(false && "decls need to be parented to a ModDecl or a RecDeclsStmt (or they must be the root mod)");
    }
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.var;
}

const tir::Var* TypeChecker::infer_mod_head(ast::ModDecl& node) {
    if (node.head)
        return node.head;

    if (node.enclosing_module) {
        // this ensures lazily inferred decls are parented to the right module
        node.head = node.infer_head(*this, *node.enclosing_module->infer_decls_in_this_builder);
    } else {
        assert(!node.super && !node.enclosing_stmt && "we expected to be inferring the head of the root node...");
        node.head = node.infer_head(*this, *root_builder);
    }
    return node.head;
}

// void TypeChecker::add_decl_to_parent_mod_sig(const ast::NamedDecl* decl) {
//     assert(decl->var && "decl must be emitted by now");
//     decl->enclosing_module->signature->mod_signature[decl->var->key] = decl->enclosing_module->sig_builder->import_signature(decl->var->signature());
// }

const ValueVar* TypeChecker::check_expr(ExprBuilder& expr_builder, ast::Expr& node, const TypeVar* expected) {
    assert(!node.value); // Nodes can only be visited once
    node.value = node.check(*this, expr_builder, expected)->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.value;
}

const ValueVar* TypeChecker::infer_expr(ExprBuilder& expr_builder, ast::Expr& node) {
    if (node.value)
        return node.value;
    node.value = node.infer(*this, expr_builder)->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.value;
}

const ValueVar* TypeChecker::check_stmt(ExprBuilder& expr_builder, ast::Stmt& node, const TypeVar* expected) {
    assert(!node.value); // Nodes can only be visited once
    node.value = node.check(*this, expr_builder, expected)->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.value;
}

const ValueVar* TypeChecker::infer_stmt(ExprBuilder& expr_builder, ast::Stmt& node) {
    if (node.value)
        return node.value;
    node.value = node.infer(*this, expr_builder)->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.value;
}

const ValueVar* TypeChecker::check_filter(ExprBuilder& expr_builder, ast::Filter& node) {
    auto& tb = expr_builder.enclosing_let_rec();
    assert(!node.value); // Nodes can only be visited once
    node.value = node.check(*this, expr_builder, tb.bool_type())->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.value;
}

const TypeVar* TypeChecker::infer_type(LetRecBuilder& b, ast::Type& node) {
    if (node.type)
        return node.type->as<TypeVar>();
    node.type = node.infer(*this, b)->as<TypeVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.type;
}

const Var* TypeChecker::infer_constant(LetRecBuilder& b, ast::Expr& node) {
    if (!node.is_constant())
        error(node.loc, "expected constant node");
    if (node.value)
        return node.value;

    ExprBuilder expr_b(b, node.loc, "expr_builder");
    node.value = node.infer(*this, expr_b)->as<ValueVar>();

    return node.value;
}

const ModVar* TypeChecker::infer_module(LetRecBuilder& b, ast::Type& node) {
    auto app = node.as<ast::TypeApp>();
    return app->path.infer(*this, b, NodeKind::Module)->as<ModVar>();
}

const TypeVar* TypeChecker::infer_field(ast::FieldDecl& node) {
    if (node.field_type)
        return node.field_type->as<TypeVar>();
    node.field_type = node.infer(*this, *node.parent->builder)->as<TypeVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.field_type;
}

const Var* TypeChecker::infer_option(ast::OptionDecl& node, std::unique_ptr<PolyParamsInfer>& parent_poly) {
    if (node.maybe_ctor_type_or_unit)
        return node.maybe_ctor_type_or_unit;
    node.maybe_ctor_type_or_unit = node.infer(*this, *node.parent->builder, parent_poly);
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.maybe_ctor_type_or_unit;
}

const TypeVar* TypeChecker::check_ptrn(LetRecBuilder& b, ast::Ptrn& node, const TypeVar* expected) {
    assert(!node.type); // Nodes can only be visited once
    node.type = node.check(*this, b, expected)->as<TypeVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.type;
}

const TypeVar* TypeChecker::infer_ptrn(LetRecBuilder& b, ast::Ptrn& node) {
    if (node.type)
        return node.type;
    node.type = node.infer(*this, b)->as<TypeVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.type;
}

const ValueVar* TypeChecker::check_ptrn_decl(LetRecBuilder& b, ast::PtrnDecl& node, const TypeVar* expected) {
    assert(!node.var); // Nodes can only be visited once
    node.var = node.check(*this, b, expected)->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.var->as<ValueVar>();
}

const ValueVar* TypeChecker::infer_ptrn_decl(LetRecBuilder& b, ast::PtrnDecl& node) {
    if (node.var)
        return node.var->as<ValueVar>();
    node.var = node.infer(*this, b)->as<ValueVar>();
    if (node.attrs)
        node.attrs->check(*this, &node);
    return node.var->as<ValueVar>();
}

const tir::TypeVar* TypeChecker::infer_ptrn_expr_together(ExprBuilder& expr_builder, ast::Ptrn& ptrn, Ptr<ast::Expr>& expr) {
    // This improves type inference for code such as `let (x, y: i64) = (1, 2);`,
    // by treating tuple elements as individual declarations.
    if (auto tuple_ptrn = ptrn.isa<ast::TuplePtrn>()) {
        if (auto tuple_expr = expr->isa<ast::TupleExpr>();
            tuple_expr && tuple_ptrn->args.size() == tuple_expr->args.size()) {
            SmallArray<const TypeVar*> args(tuple_expr->args.size());
            for (size_t i = 0, n = tuple_expr->args.size(); i < n; ++i)
                args[i] = infer_ptrn_expr_together(expr_builder, *tuple_ptrn->args[i], tuple_expr->args[i]);
            ptrn.type = expr_builder.tuple_type(args);
            return infer_expr(expr_builder, *tuple_expr)->type();
        }
    } else if (auto typed_ptrn = ptrn.isa<ast::TypedPtrn>())
        return coerce(expr_builder, &*expr, infer_ptrn(expr_builder.enclosing_let_rec(), *typed_ptrn))->type();
    return check_ptrn(expr_builder.enclosing_let_rec(), ptrn, deref(expr_builder, expr)->type());
}

const tir::ValueVar* TypeChecker::infer(Builder& b, const Loc&, const Literal& lit) {
    // These are defaults for when there is no type annotation on the literal.
    if (lit.is_integer())
        return b.typed_literal(lit, b.prim_type(ast::PrimType::I32));
    else if (lit.is_double())
        return b.typed_literal(lit, b.prim_type(ast::PrimType::F64));
    else if (lit.is_bool())
        return b.typed_literal(lit, b.bool_type());
    else if (lit.is_char())
        return b.typed_literal(lit, b.prim_type(ast::PrimType::U8));
    else if (lit.is_string()) {
        return b.typed_literal(lit, b.sized_array_type(
            b.prim_type(ast::PrimType::U8),
            lit.as_string().size() + 1,
            false));
    } else {
        assert(false);
        return b.typed_literal(lit, b.type_error());
    }
}

const tir::ValueVar* TypeChecker::check(Builder& b, const Loc& loc, const Literal& lit, const TypeVar* expected) {
    const TypeApp* _ = nullptr;
    if (match_type_var<NoRetType>(b.scope, expected))
        return infer(b, loc, lit);
    if (lit.is_integer()) {
        if (!is_int_or_float_type(expected)) {
            incompatible_type(loc, "integer literal", expected);
            return b.error_value(expected);
        }
        return b.typed_literal(lit, expected);
    } else if (lit.is_double()) {
        if (!is_float_type(expected)) {
            incompatible_type(loc, "floating point literal", expected);
            return b.error_value(expected);
        }
        return b.typed_literal(lit, expected);
    } else if (lit.is_bool()) {
        if (!is_bool_type(expected)) {
            incompatible_type(loc, "boolean literal", expected);
            return b.error_value(expected);
        }
        return b.typed_literal(lit, expected);
    } else if (lit.is_char()) {
        if (!is_prim_type(expected, ast::PrimType::U8)) {
            incompatible_type(loc, "character literal", expected);
            return b.error_value(expected);
        }
        return b.typed_literal(lit, expected);
    } else if (lit.is_string()) {
        auto typed_lit = infer(b, loc, lit);
        if (!is_subtype(typed_lit->type(), expected)) {
            incompatible_type(loc, "string literal", expected);
            return b.error_value(expected);
        }
        return typed_lit;
    } else {
        assert(false);
        return b.error_value(expected);
    }
}

std::unique_ptr<PolyParamsInfer> TypeChecker::infer_poly_params(Builder& b, const Ptr<ast::PolyParamList>& list) {
    if (!list)
        return nullptr;

    auto infer = std::make_unique<PolyParamsInfer>(b.enclosing_let_rec());
    for (size_t i = 0; i < list->params.size(); ++i) {
        check_poly_param(b, *list->params[i], list->params[i]->build_param(*this, *infer));
    }
    return std::move(infer);
}

const tir::Var* TypeChecker::check_poly_param(Builder& b, ast::PolyParam& ast, const Var* var) {
    assert(!ast.var && "cannot do this twice");
    ast.var = var;
    if (ast.attrs)
        ast.attrs->check(*this, &ast);
    return ast.var;
}

template <typename CheckFn, typename Fields>
bool TypeChecker::check_fields(
    const Loc& loc, LetRecBuilder& b, const StructType* struct_type, const TypeVar* type,
    const Fields& fields, CheckFn& check_fn, const std::string_view& msg,
    bool has_etc, bool accept_defaults)
{
    bool ok = true;
    std::vector<bool> seen(struct_type->member_count(), false);
    for (size_t i = 0, n = fields.size(); i < n; ++i) {
        // Skip the field if it is '...'
        if (fields[i]->is_etc()) {
            has_etc = true;
            continue;
        }
        auto index = struct_type->find_member(fields[i]->id.name);
        if (!index) {
            unknown_member(fields[i]->loc, struct_type, fields[i]->id.name);
            ok = false;
        }
        if (seen[*index]) {
            error(loc, "field '{}' specified more than once", fields[i]->id.name);
            ok = false;
        }
        seen[*index] = true;
        fields[i]->index = *index;
        check_fn(*fields[i], member_type(b, type, *index));
    }
    // Check that all fields have been specified, unless '...' was used
    if (!has_etc && !std::all_of(seen.begin(), seen.end(), [] (bool b) { return b; })) {
        for (size_t i = 0, n = seen.size(); i < n; ++i) {
            if (!seen[i] && (!accept_defaults || !struct_type->decl || !struct_type->decl->fields[i]->init)) {
                error(loc, "missing field '{}' in structure {}", struct_type->decl->fields[i]->id.name, msg);
                ok = false;
            }
        }
    }
    return ok;
}

void TypeChecker::check_block(const Loc& loc, const PtrVector<ast::Stmt>& stmts, bool last_semi) {
    assert(!stmts.empty());
    // Make sure there is no unreachable code and warn about statements with no effect
    for (size_t i = 0, n = stmts.size(); i < n - 1; ++i) {
        if (stmts[i]->is_jumping())
            unreachable_code(stmts[i]->loc, stmts[i + 1]->loc, stmts.back()->loc);
        else if (!stmts[i]->has_side_effect())
            warn(stmts[i]->loc, "statement with no effect");
    }
    if (last_semi && stmts.back()->is_jumping())
        unreachable_code(stmts.back()->loc, stmts.back()->loc.at_end(), loc.at_end());
}

const ValueVar* TypeChecker::addr_of(ExprBuilder& expr_builder, const Loc& loc, const ValueVar* def) {
    //if (!def->has_dep(thorin::Dep::Param)) {
    if (false) {
        assert(false);
        //return world.global(def, false, debug);
    } else {
        auto ptr = expr_builder.local_variable(loc, def->type());
        expr_builder.store(loc, ptr, def);
        return ptr;
    }
}

static inline bool is_compatible(const TypeVar* from, const TypeVar* to) {
    // This function allows casting &[&[i32 * 4] * 5] directly to `&[&[i32]]`,
    // without loading the pointer and extracting each individual elements.
    if (from == to)
        return true;
    auto from_addr_type = match_type_var<AddrType>(*from->binder, from);
    auto to_addr_type   = match_type_var<AddrType>(*to->binder, to);
    if (from_addr_type && to_addr_type && from_addr_type->addr_space == to_addr_type->addr_space) {
        auto from_array_type = match_type_var<ArrayType>(*from_addr_type->pointee->binder, from_addr_type->pointee);
        auto to_array_type   = match_type_var<ArrayType>(*to_addr_type->pointee->binder, to_addr_type->pointee);
        if (from_array_type && to_array_type)
            return is_compatible(from_array_type->elem, to_array_type->elem);
        return is_compatible(from_addr_type->pointee, to_addr_type->pointee);
    }
    return false;
}

const ValueVar* TypeChecker::cast_pointers(ExprBuilder& expr_builder, const Loc& loc, const ValueVar* src, const TypeVar* from_type, const AddrType* from_addr_type, const TypeVar* to_type, const AddrType* to_addr_type) {
    const ValueVar* addr = src;
    if (!is_compatible(from_type, to_type)) {
        // We have to downcast the value pointed at
        assert(is_subtype(from_addr_type->pointee, to_addr_type->pointee));
        auto casted_val = implicit_cast(expr_builder, loc, expr_builder.load(loc, src), to_addr_type->pointee);
        addr = addr_of(expr_builder, loc, casted_val);
    }
    return expr_builder.bitcast(loc, to_type, addr);
    //return world.bitcast(to_addr_type->convert(*this), addr, debug);
}

const tir::ValueVar* TypeChecker::implicit_cast(ExprBuilder& expr_builder, const Loc& loc, const ValueVar* src, const TypeVar* to) {
    auto from = src->type();
    // This function mirrors the subtyping relation and thus should be kept in sync
    assert(is_subtype(from, to));

    auto [from_var, from_def] = lookup_type_var(*from->binder, from);
    auto [to_var, to_def] = lookup_type_var(*to->binder, to);

    if (is_subtype(to, from) || match_type_var<TopType>(*to->binder, to))
        return src;

    if (match_type_var<BottomType>(*from->binder, from))
        return expr_builder.undef(to);

    auto to_ptr_type = match_type_var<PtrType>(*to->binder, to);
    // Casting a value to a pointer to the type of the value effectively creates an allocation
    if (to_ptr_type &&
        !to_ptr_type->is_mut &&
        to_ptr_type->addr_space == 0 &&
        is_subtype(from, to_ptr_type->pointee))
        return expr_builder.bitcast(loc, to, addr_of(expr_builder, loc, implicit_cast(expr_builder, loc, src, to_ptr_type->pointee)));

    if (auto from_ref_type = match_type_var<RefType>(*from->binder, from)) {
        if (to_ptr_type && from_ref_type->is_compatible_with(to_ptr_type) && is_subtype(from_ref_type->pointee, to_ptr_type->pointee))
            return cast_pointers(expr_builder, loc, src, from, from_ref_type, to, to_ptr_type);
        return implicit_cast(expr_builder, loc, expr_builder.load(loc, src), to);
    } else if (auto from_ptr_type = match_type_var<PtrType>(*from->binder, from); from_ptr_type && to_ptr_type) {
        assert(from_ptr_type->is_compatible_with(to_ptr_type));
        return cast_pointers(expr_builder, loc, src, from, from_ptr_type, to, to_ptr_type);
    } else if (auto from_sized_array_type = match_type_var<SizedArrayType>(*from->binder, from)) {
        // Here, the returned value does not have the target type (it is a definite array instead
        // of an indefinite one). This is because Thorin does not have indefinite array values.
        // However, this is not important since indefinite arrays can only be used with pointers,
        // and we always emit bitcasts when down-casting those.
        auto to_elem = to_def->as<ArrayType>()->elem;
        Array<const ValueVar*> elems(from_sized_array_type->size);
        for (size_t i = 0, n = from_sized_array_type->size; i < n; ++i)
            elems[i] = implicit_cast(expr_builder, loc, expr_builder.extract(loc, src, i), to_elem);
        return expr_builder.agg(loc, to, elems);
    } else if (auto from_tuple_type = match_type_var<TupleType>(*from->binder, from)) {
        Array<const ValueVar*> elems(from_tuple_type->args.size());
        for (size_t i = 0, n = from_tuple_type->args.size(); i < n; ++i)
            elems[i] = implicit_cast(expr_builder, loc, expr_builder.extract(loc, src, i), from_tuple_type->args[i]);
        return expr_builder.tuple(loc, elems);
    } else if (auto from_fn_type = match_type_var<FnType>(*from->binder, from)) {
        auto to_fn_type = match_type_var<FnType>(*to->binder, to);
        assert(to_fn_type);
        auto param = expr_builder.value_var(std::nullopt, to_fn_type->dom);
        auto fn = build_fn(expr_builder, loc, param, [&](AbstractBuilder& fn_builder) -> ValueExpr {
            ExprBuilder fn_expr_builder(fn_builder, loc, "downcast_fn");
            auto args = implicit_cast(fn_expr_builder, loc, param, from_fn_type->dom);
            // No-ret functions downcast to returning ones, but call() can't work with those (see also CallExpr, IfExpr)
            if (match_type_var<NoRetType>(*from_fn_type->codom->binder, from_fn_type->codom)) {
                auto yield_fn_type = fn_builder.fn_type(to_fn_type->codom, fn_builder.no_ret_type());
                auto yield_param = fn_builder.value_var(ast::Identifier { loc, "ret" }, yield_fn_type);
                auto control_fn = build_fn(fn_expr_builder, loc, yield_param, [&](auto& ctrl_builder) -> ValueExpr {
                    return yield_expr_scope(ctrl_builder, loc, [&](auto& eb2) -> ValueExpr {
                        fn_expr_builder.call(loc, src, args);
                        auto ret_value = fn_expr_builder.undef(to_fn_type->codom);
                        return eb2.call(loc, yield_param, ret_value);
                    });
                });
                return fn_expr_builder.finish(loc, fn_expr_builder.control(loc, control_fn));
            } else {
                // auto value = down_cast(call(def, param, debug), from_fn_type->codom, to_def->as<FnType>()->codom, debug);
                auto value = implicit_cast(fn_expr_builder, loc, fn_expr_builder.call(loc, src, args), to_fn_type->codom);
                return fn_expr_builder.finish(loc, value);
            }
        });
        return expr_builder.schedule_value(fn);
    }
    assert(false);
}

bool TypeChecker::check_filter(const Scope& scope, const ast::Expr& expr) {
    bool is_logic_and = false;
    bool is_logic_or  = false;
    bool is_mutable   = false;

    // This makes sure that the filter does not contain operators
    // that generate control-flow or side effects, since those
    // are unsupported by Thorin.
    if (auto binary_expr = expr.isa<ast::BinaryExpr>()) {
        is_logic_and = binary_expr->tag == ast::BinaryExpr::LogicAnd;
        is_logic_or  = binary_expr->tag == ast::BinaryExpr::LogicOr;
        if (!binary_expr->has_eq() && !is_logic_and && !is_logic_or)
            return check_filter(scope, *binary_expr->left) && check_filter(scope, *binary_expr->right);
    } else if (auto unary_expr = expr.isa<ast::UnaryExpr>()) {
        switch (unary_expr->tag) {
            case ast::UnaryExpr::Not:
            case ast::UnaryExpr::Plus:
            case ast::UnaryExpr::Minus:
            case ast::UnaryExpr::Known:
                return check_filter(scope, *unary_expr->arg);
            default:
                break;
        }
    } else if (auto call_expr = expr.isa<ast::CallExpr>()) {
        return
            match_type_var<tir::ArrayType>(scope, remove_ref(scope, call_expr->callee->value->type()).second) &&
            check_filter(scope, *call_expr->callee) &&
            check_filter(scope, *call_expr->arg);
    } else if (expr.isa<ast::PathExpr>()) {
        if (auto ref_type = match_type_var<tir::RefType>(scope, expr.value->type()); ref_type && ref_type->is_mut)
            is_mutable = true;
        else
            return true;
    } else if (expr.isa<ast::LiteralExpr>()) {
        return true;
    } else if (auto proj = expr.isa<ast::ProjExpr>()) {
        //This needs to be supported to inspect struct and tuple members.
        //TODO: Not sure if this check coveres all possible problematic cases.
        return check_filter(scope, *proj->expr);
    }

    error(expr.loc, "unsupported expression in filter");
    if (is_logic_or)
        note("use '|' instead of '||'");
    else if (is_logic_and)
        note("use '&' instead of '&&'");
    else if (is_mutable)
        note("cannot use mutable variables in filters");
    return false;
}

void TypeChecker::check_refutability(const ast::Ptrn& ptrn, bool must_be_trivial) {
    if (must_be_trivial != convert_ptrn(*root_builder, ptrn)->is_trivial())
        invalid_ptrn(ptrn.loc, must_be_trivial);
}

bool TypeChecker::check_attrs(const ast::NamedAttr& named_attr, const ArrayRef<AttrCase>& cases) {
    assert(!named_attr.checked && "don't check attributes twice");
    std::unordered_map<const AttrCase*, ast::Attr*> seen;
    for (auto& attr : named_attr.args) {
        auto it = std::find_if(cases.begin(), cases.end(), [&] (auto& attr_type) {
            return attr_type.name == attr->name;
        });
        if (it == cases.end()) {
            error(attr->loc, "unsupported attribute '{}'", attr->name);
            return false;
        }

        assert(!attr->checked && "don't check attributes twice");
        if (!seen.emplace(it, attr.get()).second) {
            error(attr->loc, "redeclaration of attribute '{}'", attr->name);
            note(seen[it]->loc, "previously declared here");
            return false;
        }
    }

    for (auto [cas, attr] : seen) {
        if (auto literal_attr = attr->isa<ast::LiteralAttr>()) {
            if (cas->f_lit && cas->lit_type == AttrCase::Integer && literal_attr->lit.is_integer()) {
                (*cas->f_lit)(*literal_attr);
                literal_attr->checked = true;
                continue;
            }
            if (cas->f_lit && cas->lit_type == AttrCase::String && literal_attr->lit.is_string()) {
                (*cas->f_lit)(*literal_attr);
                literal_attr->checked = true;
                continue;
            }
        } else if (auto path_attr = attr->isa<ast::PathAttr>(); path_attr && cas->f_path) {
            (*cas->f_path)(*path_attr);
            path_attr->checked = true;
            continue;
        } else if (auto named_attr2 = attr->isa<ast::NamedAttr>(); named_attr2 && cas->f_named) {
            (*cas->f_named)(*named_attr2);
            attr->checked = true;
            continue;
        }
        error(attr->loc, "malformed '{}' attribute", attr->name);
        return false;
    }
    return true;
}

template <typename InferElems>
const TypeVar* TypeChecker::infer_array(
    Builder& b,
    const Loc& loc,
    const std::string_view& msg,
    size_t elem_count,
    bool is_simd,
    const InferElems& infer_elems)
{
    auto& s = b.scope;
    if (elem_count == 0) {
        cannot_infer(loc, msg);
        return b.type_error();
    }
    const TypeVar* elem_type = infer_elems();
    if (is_simd && !(match_type_var<PrimType>(s, elem_type) || match_type_var<PtrType>(s, elem_type))) {
        invalid_simd(loc, elem_type);
        return b.type_error();
    }
    return b.sized_array_type(elem_type, elem_count, is_simd);
}

template <typename CheckElems>
const TypeVar* TypeChecker::check_array(
    Builder& b,
    const Loc& loc,
    const std::string_view& msg,
    const TypeVar* expected,
    size_t elem_count,
    bool is_simd,
    const CheckElems& check_elems)
{
    auto& s = b.scope;
    auto array_type = match_type_var<ArrayType>(s, remove_ptr(b.scope, expected).second);
    if (!array_type) {
        incompatible_type(loc, msg, expected);
        return b.type_error();
    }
    if (!!is_simd_type(array_type) != is_simd) {
        incompatible_type(loc, (is_simd ? "simd " : "non-simd ") + std::string(msg), expected);
        return b.type_error();
    }
    auto elem_type = array_type->elem;
    if (is_simd && !(match_type_var<PrimType>(s, elem_type) || match_type_var<PtrType>(s, elem_type))) {
        invalid_simd(loc, elem_type);
        return b.type_error();
    }
    check_elems(elem_type);
    if (auto sized_array_type = array_type->isa<artic::SizedArrayType>();
        sized_array_type && elem_count != sized_array_type->size) {
        error(loc, "expected {} array element(s), but got {}",
            sized_array_type->size, elem_count);
        return b.type_error();
    }
    return b.sized_array_type(elem_type, elem_count, is_simd);
}

const TypeVar* TypeChecker::infer_record_type(Builder& b, const TypeVar* type, const TypeApp* type_app, const StructType* struct_type, std::optional<size_t>& index) {
    // If the structure type comes from an option, return the corresponding enumeration type
    if (struct_type->decl) if (auto option_decl = struct_type->decl->isa<ast::OptionDecl>()) {
        index = std::find_if(
            option_decl->parent->options.begin(),
            option_decl->parent->options.end(),
            [&] (auto& option) {
                if (auto [app, _, _2] = match_type_app_unapplied_generic(b.scope, type); app) {
                    if (app->applicand() == option->var)
                        return true;
                }
                return option->struct_type == type->as<TypeVar>();
            })
            - option_decl->parent->options.begin();
        assert(index < option_decl->parent->options.size());
        auto enum_type_or_ctor = infer_mod_decl(*option_decl->parent);
        if (type_app)
            return b.type_app(enum_type_or_ctor->as<CtorVar>(), type_app->args);
        return enum_type_or_ctor->as<TypeVar>();
    }
    //return type_app ? builder().as_type(type_app->instantiate(builder().enclosing_module())) : type;
    return type;
}

size_t TypeChecker::resolve_integer_constant(const Scope& scope, const Loc& loc, const ValueVar* value, const ast::Node* node, const std::string_view& element) {
    const ValueDef* peeked_value = resolve_value_var(scope, value);
    const GlobalVariable* last_global = nullptr;
    bool mut = false;

    //Collect static integers as potential constants.
    //This allows using such values to be used e.g. as array and vector sizes.
    while (true) {
        if (auto global = artic::isa<const GlobalVariable*>(peeked_value)) {
            last_global = global;
            auto ref_t = global->resolve_type(scope);
            if (ref_t->is_mut) {
                mut = true;
                break;
            }
            if (!global->init) {
                break;
            }
            //Track implicit casts as those can appear if one static is initialized from another.
            if (auto seq = std::get_if<const Seq*>(&*global->init)) {
                const ValueVar* valuevar = *std::get_if<const ValueVar*>(&(*seq)->yield);
                for (auto bind : (*seq)->evaluate) {
                    if (bind.var == valuevar) {
                        if (auto cast = artic::isa<const ImplicitCast*>(bind.value)) {
                            valuevar = cast->src;
                        } else {
                            break;
                        }
                    }
                }
                assert(valuevar);
                peeked_value = resolve_value_var(scope, valuevar);
                continue;
            } else if (auto def = std::get_if<const ValueVar*>(&*global->init)) {
                peeked_value = resolve_value_var(scope, *def);
                continue;
            }
            break;
        }
        break;
    }

    if (auto typed_lit = artic::isa<const TypedLiteral*>(peeked_value)) {
        if (typed_lit->value.is_integer())
           return typed_lit->value.as_integer();
    }
    error(loc, "{} can only be a literal, or a constant", element);
    if (last_global && last_global->decl) {
        if (mut)
            note(last_global->decl->loc, "{} is mutable", *node);
        if (!last_global->init)
            note(last_global->decl->loc, "{} lacks an initializer", *node);
        if (last_global->init)
            note(last_global->decl->loc, "{} is not of an integer type", *node);
    }
    return 0;
}

const ModVar* TypeChecker::find_valid_impl(const Loc& loc, const SigVar* required_sig, UnifyState& us, std::shared_ptr<SymbolTable> table) {
    while (table) {
        std::vector<std::tuple<const ast::ModDecl*, const SigVar*>> candidates;

        for (auto [_, symbol] : table->symbols) {
            if (auto mod_decl = symbol.decl->isa<ast::ModDecl>()) {
                if (mod_decl->is_sig)
                    continue;
                // TODO: deal with polymorphic modules
                if (mod_decl->poly_params)
                    continue;

                for (auto [impl, sig] : mod_decl->implemented_signatures) {
                    if (!impl)
                        continue;
                    auto dup = us.clone();
                    bool can_unify = unify_signatures(sig, required_sig, &*dup);
                    if (can_unify) {
                        candidates.push_back({mod_decl, sig});
                    }
                }
            }
        }

        if (candidates.size() == 1) {
            auto [mod_decl, sig] = candidates[0];
            bool ok = unify_signatures(sig, required_sig, &us);
            assert(ok && "we unified this before, why doesn't it work now ?");
            return mod_decl->mod_var;
        } else if (candidates.size() > 1) {
            error(loc, "Too many candidates for signature {}", *required_sig);
        }

        table = table->parent;
    }
    return nullptr;
}

namespace ast {

/*const tir::Var* Node::check(TypeChecker& checker, const artic::TypeVar* expected) {
    assert(false);
    // // By default, try to infer, and then check that types match
    // auto val = checker.infer_value(*this);
    // if (val->type() != expected)
    //     return checker.incompatible_types(loc, val->type(), expected);
    // return val;
}*/

const tir::Var* Expr::infer(TypeChecker& checker, tir::ExprBuilder& expr_builder) {
    checker.cannot_infer(loc, "expression");
    return expr_builder.error_value();
}

const tir::Var* Ptrn::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    checker.cannot_infer(loc, "pattern");
    return b.error_value();
}

const tir::Var* Decl::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    checker.cannot_infer(loc, "declaration");
    return b.error_value();
}

const tir::Var* Ptrn::check(TypeChecker& checker, LetRecBuilder& b, const artic::TypeVar* expected) {
    // Patterns use the inverted subtype relation: In this case, the expected type
    // is assumed to be the type of the expression bound by the pattern, and thus
    // must be a subtype of the pattern type.
    auto type = checker.infer_ptrn(b, *this);
    if (!is_subtype(expected, type)) {
        checker.incompatible_types(loc, type, expected);
        return b.type_error();
    }
    return type;
}

// Path ----------------------------------------------------------------------------

std::optional<Path::Elem::Inferred> Path::Elem::infer(TypeChecker& checker, Builder& b, size_t i, const Path& path, Inferred* prev, std::optional<tir::NodeKind> expected_kind) const {
    if (!prev) {
        if (auto use = path.start_decl->isa<UseDecl>(); use && use->is_alias()) {
            return use->path.infer_path(checker, b, expected_kind);
        } else if (auto ptrn_decl = path.start_decl->isa<PtrnDecl>()) {
            // assert(ptrn_decl->tir && "PtrnDecls encountered here should be already emitted.");
            return Inferred { .var = checker.infer_ptrn_decl(b.enclosing_let_rec(), *ptrn_decl) };
        } else if (auto poly_param = path.start_decl->isa<ast::PolyParam>()) {
            assert(poly_param->var && "polymorphic parameters must be inferred before use");
            const Var* var = poly_param->var;
            return Inferred { .var = var };
        } else if (auto mod_decl = path.start_decl->isa<ast::ModDecl>()) {
            return Inferred {
                .var = checker.infer_mod_head(*mod_decl),
                .decl = mod_decl,
                .mod_decl = mod_decl
            };
        } else {
            auto var = checker.infer_mod_decl(*path.start_decl);
            return Inferred {
                .var = var,
                .decl = path.start_decl
            };
        }
    }

    if (prev->mod_decl || prev->var->kind() == NodeKind::Module) {
        if (is_super()) {
            if (!prev->mod_decl) {
                checker.error(loc, "'super' can only be used on known modules");
                return std::nullopt;
            }
            if (prev->mod_decl->super) {
                return Inferred {
                    .var = checker.infer_mod_head(*prev->mod_decl->super),
                    .mod_decl = prev->mod_decl->super,
                };
            } else {
                checker.error(loc, "'super' cannot be used on the root module");
            }
            return std::nullopt;
        }

        // Allow lazily entering and inferring module contents
        if (prev->mod_decl) {
            for (auto& decl : prev->mod_decl->decls) {
                if (auto named_decl = decl->isa<NamedDecl>()) {
                    if (named_decl->id.name == id.name) {
                        if (auto use = decl->isa<UseDecl>(); use && use->is_alias()) {
                            return use->path.infer_path(checker, b, expected_kind);
                        }
                        if (auto mod_decl = decl->isa<ModDecl>()) {
                            return Inferred {
                                .var = checker.infer_mod_head(*mod_decl),
                                .decl = mod_decl,
                                .mod_decl = mod_decl
                            };
                        }
                        // if this is the last part of the path, make sure we fully infer whatever we have
                        // if (expected_kind == NodeKind::Signature) {
                        //     if (i == path.elems.size() - 1 && !inferred.sig->is_complete())
                        //         checker.infer_mod_decl(*named_decl);
                        //     return inferred;
                        // }
                        return Inferred {
                            .var = checker.infer_mod_decl(*named_decl),
                            .decl = named_decl
                        };
                    }
                }
            }
            checker.unknown_module_member(loc, *prev, id.name);
            return std::nullopt;
        }

        assert(prev->var);
        auto prev_mod_var = prev->var->as<ModVar>();

        // propagate signature errors atp
        if (match_sig_var<SigError>(*prev_mod_var->signature()->binder, prev_mod_var->signature()))
            return std::nullopt;

        auto key = checker.infer_key(id);
        auto [member, member_s] = lookup_module_member(b.scope, prev_mod_var->signature(), key);
        if (!member) {
            checker.unknown_module_member(loc, *prev, id.name);
            return std::nullopt;
        }

        return Inferred { .var = b.mod_access(prev_mod_var, key) };
    }
    if (is_super()) {
        assert(prev);
        checker.error(loc, "'super' can only be used on modules");
        return std::nullopt;
    }

    if (auto prev_elem_type = prev->var->isa<tir::TypeVar>()) {
        auto [type_app, enum_type, body_s] = match_type_app_unapplied<EnumType>(b.scope, prev_elem_type);
        if (enum_type) {
            auto index = enum_type->find_member(id.name);
            if (!index) {
                checker.unknown_member(loc, enum_type, id.name);
                return std::nullopt;
            }
            auto& option = *enum_type->decl->options[*index];
            // if the option is record-like, this syntax refers to the hidden underlying type
            // TODO: prevent accessing said type outside intended locations
            if (option.struct_type) {
                auto type = option.struct_type->isa<tir::TypeVar>();
                if (type_app)
                    type = b.type_app(option.struct_type->as<CtorVar>(), type_app->args);
                return Inferred {
                    .option = Inferred::Option {
                        .parent_type = prev_elem_type,
                        .index = option.index,
                        .struct_type = type,
                    },
                };
            }
            auto ctor = option.ctor_or_default_value(checker);
            // apply the type args given to the enum
            if (type_app)
                ctor = b.value_app(ctor->as<CtorVar>(), type_app->args);
            return Inferred {
                .var = ctor,
                .option = Inferred::Option {
                    .parent_type = prev_elem_type,
                    .index = option.index,
                },
            };
        }
    }
    checker.expected(loc,"module or enum");
    return std::nullopt;
}

bool check_mod_implements_sig(TypeChecker& checker, Builder& builder, const Loc& loc, UnifyState& us, const ModDecl& decl, const std::unordered_map<const Key*, const SigVar*>& contents, const SigVar* super_sig, bool failure_as_error) {
    // if (unify_signatures(mod->signature(), super_sig, &us))
    //     return true;

    // actual modules should not have 'incomplete' signatures!
    // const ModSignature* ms = match_sig_var<ModSignature>(builder.scope, mod->signature());
    // assert(ms);

    bool unification_success = enter_incomplete_signatures(true, true, *super_sig->binder, super_sig, us, [&](const Scope& scope, const SigVar* inner_must_implement_sig, UnifyState& us2) -> bool {
        const ModSignature* must_implement_mod_sig = match_sig_var<ModSignature>(scope, inner_must_implement_sig);
        for (auto [key, super_elem] : must_implement_mod_sig->elems) {
            const SigVar* sig = contents.contains(key) ? contents.find(key)->second : nullptr;
            if (!sig) {
                if (failure_as_error)
                    checker.error("missing member '{}', required by signature '{}'", key->name, *super_sig);
                return false;
            }
            // and we must fit their types
            if (!unify_signatures(sig, super_elem, &us2)) {
                if (failure_as_error)
                    checker.error("member '{}' does not conform to signature '{}' requirements", key->name, *super_sig);
                return false;
            }
        }
        return true;
    });
    // if (!can_unify_signatures(*infer_decls_in_this_builder, sig_var, must_implement_sig)) {
    if (!unification_success) {
        if (failure_as_error)
            checker.error(loc, "module '{}' does not implement signature '{}'", decl, *super_sig);
        return false;
        // signature_implements(sig_var, must_impl);
    }
    return true;
}

std::optional<Path::Elem::Inferred> Path::Elem::infer_poly_args(TypeChecker& checker, tir::Builder& b, size_t path_idx, const Path& path, const Inferred& inferred, std::optional<FnCallInferenceContext> infer_fn_call) const {
    // if this is a use and we're not providing args, bail on inference
    if (path.is_use_path_ && args.size() == 0) {
        return inferred;
    }

    const SigVar* applicand_ctor_sig = nullptr;
    int depth = 0;
    if (auto ctor_var = inferred.var->isa<CtorVar>()) {
        applicand_ctor_sig = ctor_var->ctor_sig;
        auto ctor_sig = resolve_sig_var(b.scope, applicand_ctor_sig)->as<CtorSignature>();
        depth = ctor_sig->depth(b.scope);
    }

    UnifyState us(b);
    // std::vector<std::unique_ptr<UnifyFrame>> frames;

    const Var* var = inferred.var;

    //std::vector<const Var*> consumed_args;
    size_t total_args = 0;
    std::optional<NodeKind> output_kind;
    const Scope* scope = &b.scope;
    for (int d = 0; d < depth; d++) {
        auto ctor_sig = resolve_sig_var(b.scope, applicand_ctor_sig)->as<CtorSignature>();
        assert(ctor_sig);

        const CtorVar* ctor_var = var ? var->as<CtorVar>() : nullptr;
        UnifyFrame* frame = nullptr;
        if (ctor_var) {
            if (auto ctor = match_ctor_var<Constructor>(*scope, ctor_var)) {
                us.super.emplace_back(std::make_unique<UnifyFrame>(b, ctor));
                frame = &*us.super.back();

                auto [pvar, pscope] = ctor->peek_body();
                var = pvar;
                scope = &pscope;
            }
        }
        if (!frame) {
            us.super.emplace_back(std::make_unique<UnifyFrame>(b, ctor_sig));
            frame = &*us.super.back();
        }
        // us.super.push_back(frame);

        const size_t count = ctor_sig->dom.size();
        std::vector<const Var*> poly_args(count);
        for (size_t i = 0; i < count; i++) {
            if (total_args + i < args.size()) {
                if (ctor_sig->dom[i] == NodeKind::Type)
                    poly_args[i] = checker.infer_type(b.enclosing_let_rec(), *args[total_args + i]);
                else if (ctor_sig->dom[i] == NodeKind::Module) {
                    auto mod_arg = checker.infer_module(b.enclosing_let_rec(), *args[total_args + i]);
                    //check_mod_implements_sig(checker, b, loc, us, mod_arg, frame->ctor->params[i]->as<ModVar>()->signature(), true);
                    poly_args[i] = mod_arg;
                } else {
                    assert(false);
                }
            }

            if (poly_args[i] && frame) {
                bool ok = frame->unified[i]->constrain(poly_args[i], us);
                if (!ok) {
                    assert(false);
                }
            }
        }

        total_args += count;
        // for (auto arg : poly_args)
        //     consumed_args.push_back(arg);

        if (auto has_more_curry = std::get_if<const SigVar*>(&ctor_sig->codom)) {
            applicand_ctor_sig = *has_more_curry;
        } else {
            // var = nullptr;
            applicand_ctor_sig = nullptr;
            output_kind = std::get<NodeKind>(ctor_sig->codom);
        }
    }

    if (args.size() > total_args) {
        checker.error(args[total_args]->loc, "polymorphic arguments are not allowed here");
        return std::nullopt;
    }

    if (applicand_ctor_sig && !path.is_use_path_) {
        // we allow leaving out type params when importing definitions
        auto ctor_sig = match_sig_var<CtorSignature>(*scope, applicand_ctor_sig);
        assert(ctor_sig);
        // todo compute whole domain size
        checker.error(loc, "expected {} type argument(s), but got {}", total_args + ctor_sig->dom.size(), args.size());
        return std::nullopt;
    }

    if (total_args > 0) {
        //if (std::get_if<NodeKind>(&ctor_sig->codom) && args.size() < ctor_sig->dom.size() && infer_fn_call) {
            // std::vector<const Var*> poly_args(ctor_sig->dom.size());
            // auto [body, body_scope] = val_ctor->peek_body();
        if (output_kind == NodeKind::Value && infer_fn_call) {
            const tir::FnType* body_type = match_type_var<tir::FnType>(*scope, var->as<ValueVar>()->type());
            bool fn_unify_ok = true;
            // this coercion actually makes things worse because it infers the fn argument without constraining it to the fn domain properly
            // TODO: we can be much smarter about this and coerce the arguments that are explicitly provided at this point
            if (args.size() < total_args) {
                auto arg_type = checker.try_coerce(infer_fn_call->callsite_builder, *scope, infer_fn_call->arg, match_type_var<tir::FnType>(*scope, var->as<ValueVar>()->type())->dom);
                fn_unify_ok &= unify_types(arg_type, body_type->dom, &us);
            }
            if (infer_fn_call->ret_type)
                fn_unify_ok &= unify_types(infer_fn_call->ret_type, body_type->codom, &us);
            if (!fn_unify_ok) {
                checker.error(loc, "cannot infer polymorphic arguments for call");
                return std::nullopt;
            }
            // if (!checker.infer_fn_args(b, loc, val_ctor, arg_type, infer_fn_call->ret_type, poly_args))
            //     return std::nullopt;
            // return Inferred {
            //     .var = inferred.var ? b.enclosing_let_rec().value_app(inferred.var->as<CtorVar>(), poly_args) : nullptr,
            // };
        }

        // collect final arguments
        std::vector<const Var*> consumed_args;
        Array<UnifyFrame*> frames(us.super.size());
        for (size_t i = 0; i < frames.size(); i++)
            frames[i] = &*us.super[i];
        for (auto frame : frames) {
            for (size_t i = 0; i < frame->unified.size(); i++) {
                if (auto mod_unifier = frame->unified[i]->isa<UnifyModVar>(); mod_unifier && !mod_unifier->result) {
                    if (frame->ctor) {
                        if (auto mod_var = frame->ctor->params[i]->isa<ModVar>()) {
                            if (mod_var->is_impl_param) {
                                assert(path.symbol_table);
                                auto required_sig = mod_var->signature();
                                auto impl = checker.find_valid_impl(loc, required_sig, us, path.symbol_table);
                                if (impl) {
                                    bool ok = frame->unified[i]->constrain(impl, us);
                                    assert(ok);
                                }
                            }
                        }
                    }
                }
            }

            auto [ok, resolved] = frame->resolve(us, true);
            if (!ok) {
                for (size_t i = 0, n = resolved.size(); i < n; ++i) {
                    if (!resolved[i]) {
                        size_t idx = consumed_args.size() + i;
                        if (frame->ctor)
                            checker.error(loc, "cannot infer {} argument for parameter '{}'", kind2str(frame->unified[i]->kind), frame->ctor->params[i]->id->name);
                        else
                            checker.error(loc, "cannot infer {} argument for parameter #{} of '{}'", kind2str(frame->unified[i]->kind), idx, inferred.var);
                        return std::nullopt;
                    }
                }
                return std::nullopt;
            }
            for (auto arg : resolved) {
                consumed_args.push_back(arg);
            }
        }

        assert(output_kind);
        switch (*output_kind) {
            case NodeKind::Type: return Inferred {
                .var = inferred.var ? b.enclosing_let_rec().type_app(inferred.var->as<CtorVar>(), consumed_args) : nullptr,
            };
            case NodeKind::Value: return Inferred {
                .var = inferred.var ? b.enclosing_let_rec().value_app(inferred.var->as<CtorVar>(), consumed_args) : nullptr,
            };
            case NodeKind::Module: return Inferred {
                .var = inferred.var ? b.enclosing_let_rec().mod_app(inferred.var->as<CtorVar>(), consumed_args) : nullptr,
            };
            case NodeKind::Signature: return Inferred {
                .var = inferred.var ? b.enclosing_let_rec().sig_app(inferred.var->as<CtorVar>(), consumed_args) : nullptr,
            };
            default: assert(false); return std::nullopt;
        }
    } else {
        return inferred;
    }
}

std::optional<Path::Elem::Inferred> Path::infer_path(TypeChecker& checker, Builder& b, std::optional<tir::NodeKind> expected_kind, std::optional<FnCallInferenceContext> infer_fn_call) const {
    std::optional<Path::Elem::Inferred> prev;
    for (size_t i = 0, n = elems.size(); i < n; ++i) {
        auto& elem = elems[i];
        prev = elem.infer(checker, b, i, *this, prev ? &*prev : nullptr, i == n - 1 ? expected_kind : std::nullopt);
        // give up when an element fails to infer
        if (!prev)
            return std::nullopt;
        if (prev->option) {
            if (i + 1 < elems.size()) {
                checker.error(elems[i + 1].loc, "enum option must be last element in a path");
                return std::nullopt;
            }
            return prev;
        }

        assert(prev->var);
        // Treat tuple-like structure constructors as functions
        if (expected_kind == NodeKind::Value && prev->var->kind() != NodeKind::Value) {
            const Scope* type_s = &b.scope;
            auto type = prev->var->isa<TypeVar>();
            // enter polymorphic types...
            if (auto ctor_var = prev->var->isa<CtorVar>()) {
                auto type_ctor = match_ctor_var<TypeCtor>(b.scope, ctor_var);
                // TODO: if ctors get signatures, update this
                if (type_ctor) {
                    auto [inner_def, inner_scope] = enter_type_expr_generic(*type_s, type_ctor->body_expr());
                    type = inner_def;
                    type_s = &inner_scope;
                }
            }
            if (type) {
                assert(type_s);
                if (auto [_, struct_type, _2] = match_type_app_unapplied<StructType>(*type_s, type); struct_type && struct_type->is_tuple_like()) {
                    auto decl = struct_type->decl->as<StructDecl>();
                    prev = Elem::Inferred { .var = decl->ctor_or_default_value(checker) };
                }
            }
        }

        if (prev)
            prev = elem.infer_poly_args(checker, b, i, *this, *prev, (i == n - 1) ? infer_fn_call : std::nullopt);
    }
    return prev;
}

const tir::TypeVar* Path::infer_record_constructor(TypeChecker& checker, Builder& b) {
    auto inferred = infer_path(checker, b, NodeKind::Type);
    if (!inferred)
        return nullptr;
    // If the path points to an enum option, it _must_ point at one that is struct-like
    if (inferred->option) {
        if (!inferred->option->struct_type) {
            checker.error(loc, "this enum option uses tuple syntax, not record syntax");
            return nullptr;
        }
        return inferred->option->struct_type;
    } else {
        auto record_type = inferred->var->isa<tir::TypeVar>();
        if (!record_type) {
            checker.expected(loc, inferred->var, "record type");
            return nullptr;
        }
        return record_type;
    }
}

const tir::Var* Path::infer(TypeChecker& checker, Builder& b, std::optional<NodeKind> expected_kind, std::optional<FnCallInferenceContext> infer_fn_call) const {
    // if (elems.back().is_wildcard())
    //     return nullptr;

    auto inferred = infer_path(checker, b, expected_kind, infer_fn_call);
    if (!inferred) {
        if (expected_kind == NodeKind::Value) {
            return b.error_value();
        }
        if (expected_kind == NodeKind::Type) {
            return b.type_error();
        }
        if (expected_kind == NodeKind::Module) {
            return b.mod_error();
        }
        assert(false);
        return nullptr;
    }

    // if (expected_kind == NodeKind::Signature) {
    //     assert(false);
    //     // if (inferred->sig) {
    //     //     if (inferred->sig->is_complete())
    //     //         return checker.builder().enclosing_module().import_signature(inferred->sig);
    //     //     checker.error(loc, "cannot infer the signature of imported declaration");
    //     // }
    //     // return nullptr;
    // }

    auto var = inferred->var;
    assert(var);

    if (expected_kind == NodeKind::Value) {
        if (var->kind() == expected_kind)
            return var->as<ValueVar>();
        checker.error(loc, "expected a value but got a {}", kind2str(var->kind()));
        return b.error_value();
    }

    if (expected_kind == NodeKind::Type) {
        if (var->kind() == expected_kind)
            return var->as<TypeVar>();
        checker.error(loc, "expected a type but got a {}", kind2str(var->kind()));
        return b.type_error();
    }

    if (expected_kind)
        check_kind(checker, *this, var, *expected_kind);

    return var;
}

// Filter --------------------------------------------------------------------------

const tir::Var* Filter::check(TypeChecker& checker, tir::ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    if (expr) {
        checker.check_expr(expr_builder, *expr, expected);
        checker.check_filter(expr_builder.scope, *expr);
        return expr->value;
    }
    return b.typed_literal(Literal(true), expected);
}

// Attributes ----------------------------------------------------------------------

void NamedAttr::check(TypeChecker& checker, const ast::Node* node) {
    if (checked)
        return;
    checker.invalid_attr(loc, name);
}

void PathAttr::check(TypeChecker& checker, const ast::Node*) {
    checker.invalid_attr(loc, name);
}

void LiteralAttr::check(TypeChecker& checker, const ast::Node*) {
    checker.invalid_attr(loc, name);
}

void AttrList::check(TypeChecker& checker, const ast::Node* parent) {
    for (auto& arg : args)
        arg->check(checker, parent);
}

// Types ---------------------------------------------------------------------------

const tir::Var* PrimType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    return b.prim_type(tag);
}

const tir::Var* ErrorType::infer(TypeChecker&, tir::LetRecBuilder&) {
    assert(false && "we should not proceed to type-checking if the parser has produced error nodes.");
}

const tir::Var* TupleType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    SmallArray<const artic::TypeVar*> arg_types(args.size());
    for (size_t i = 0, n = args.size(); i < n; ++i)
        arg_types[i] = checker.infer_type(b, *args[i]);
    return b.tuple_type(arg_types);
}

const tir::Var* SizedArrayType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    auto elem_type = checker.infer_type(b, *elem);
    if (is_simd && !(match_type_var<artic::PrimType>(*elem_type->binder, elem_type) || match_type_var<artic::PtrType>(*elem_type->binder, elem_type))) {
        checker.invalid_simd(loc, elem_type);
        return b.type_error();
    }

    if (std::holds_alternative<ast::Path>(size)) {
        auto &path = std::get<ast::Path>(size);
        auto value = path.infer(checker, b, NodeKind::Value)->as<ValueVar>();
        size = checker.resolve_integer_constant(b.scope, path.loc, value, &path, "sized array size");
    }

    return b.sized_array_type(elem_type, std::get<size_t>(size), is_simd);
}

const tir::Var* UnsizedArrayType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    auto type = b.unsized_array_type(checker.infer_type(b, *elem));
    checker.error(loc, "unsized array types cannot be used directly");
    checker.note("use '{}' instead", *b.ptr_type(type, false, 0));
    return b.type_error();
}

const tir::Var* FnType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    if (to->isa<ast::NoCodomType>())
        return b.cn_type(checker.infer_type(b, *from));
    return b.fn_type(checker.infer_type(b, *from), checker.infer_type(b, *to));
}

const tir::Var* PtrType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    const tir::TypeVar* pointee_type = nullptr;
    if (auto unsized_array_type = pointee->isa<UnsizedArrayType>())
        pointee_type = b.unsized_array_type(checker.infer_type(b, *unsized_array_type->elem));
    else
        pointee_type = checker.infer_type(b, *pointee);
    return b.ptr_type(pointee_type, is_mut, addr_space);
}

const tir::Var* TypeApp::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    return path.infer(checker, b, NodeKind::Type);
}

const tir::Var* NoCodomType::infer(TypeChecker& checker, tir::LetRecBuilder& b) {
    return b.no_ret_type();
}

// Statements ----------------------------------------------------------------------

const tir::Var* LetStmt::infer(TypeChecker& checker, tir::ExprBuilder& expr_builder) {
    LetRecBuilder& type_b = expr_builder.enclosing_let_rec();
    if (init) {
        checker.infer_ptrn_expr_together(expr_builder, *ptrn, init);
        checker.bind_ptrn_params(type_b, expr_builder, *ptrn, init->value);
    } else {
        auto ptrn_type = checker.infer_ptrn(type_b, *ptrn);
        checker.bind_ptrn_params(type_b, expr_builder, *ptrn, type_b.undef(ptrn_type));
    }
    assert(ptrn->type);
    checker.check_refutability(*ptrn, true);
    return type_b.unit();
}

const tir::Var* LetStmt::check(TypeChecker& checker, ExprBuilder& expr_builder, const tir::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    checker.expect(loc, b.unit_type(), expected);
    return infer(checker, expr_builder);
}

const tir::Var* RecDeclsStmt::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    return b.unit();
}

const tir::Var* RecDeclsStmt::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    checker.expect(loc, b.unit_type(), expected);
    return b.unit();
}

const tir::Var* ExprStmt::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return checker.deref(expr_builder, expr);
}

const tir::Var* ExprStmt::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    return checker.coerce(expr_builder, &*expr, expected);
}

// Expressions ---------------------------------------------------------------------

const tir::Var* Expr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto inferred = checker.infer_expr(expr_builder, *this);
    checker.expect(loc, inferred->type(), expected);
    return inferred;
}

const tir::Var* TypedExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return checker.coerce(expr_builder, &*expr, checker.infer_type(expr_builder.enclosing_let_rec(), *type));
}

const tir::Var* PathExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return path.infer(checker, expr_builder, NodeKind::Value);
}

const tir::Var* LiteralExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return checker.infer(expr_builder, loc, lit);
}

const tir::Var* LiteralExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    return checker.check(expr_builder, loc, lit, expected);
}

const tir::Var* FieldExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    return checker.coerce(expr_builder, &*expr, expected);
}

const tir::Var* RecordExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    auto record_type = expr ? checker.deref(expr_builder, expr)->type() : path->infer_record_constructor(checker, expr_builder);
    if (!record_type)
        return b.error_value(b.type_error());

    auto [type_app, struct_type, _] = match_type_app_unapplied<artic::StructType>(b.scope, record_type);
    if (!struct_type ||
        struct_type->is_tuple_like()) {
        checker.type_expected(expr ? expr->loc : this->loc, record_type, "record-like structure");
        return b.error_value();
    }
    auto check_fn = [&](ast::Expr& expr, const tir::TypeVar* type) { return checker.check_expr(expr_builder, expr, type); };
    bool fields_ok = checker.check_fields(loc, b, struct_type, record_type, fields, check_fn, "expression", static_cast<bool>(expr), true);
    auto type = checker.infer_record_type(expr_builder, record_type, type_app, struct_type, variant_index);
    if (!fields_ok)
        return expr_builder.error_value(type);
    if (expr) {
        const ValueVar* agg = expr->value;
        for (auto& field : fields) {
            assert(field->value);
            auto idx = b.typed_literal(artic::Literal(uint64_t(field->index)), b.prim_type(ast::PrimType::U64));
            agg = expr_builder.insert(loc, agg, idx, field->value);
        }
        return agg;
    } else {
        Array<const ValueVar*> ops(struct_type->member_count());
        for (auto& field : fields) {
            assert(field->value);
            ops[field->index] = field->value;
        }
        for (size_t i = 0, n = ops.size(); i < n; ++i) {
            if (!ops[i]) // check_fields already validated this is safe.
                ops[i] = expr_builder.call(loc, struct_type->decl->fields[i]->default_value_fn, expr_builder.unit());
        }
        auto agg = expr_builder.agg(loc, record_type, ops);
        if (variant_index) {
            agg = expr_builder.variant(loc, type, *variant_index, agg);
        }
        return agg;
    }
}

const tir::Var* TupleExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    SmallArray<const artic::ValueVar*> tir_args(args.size());
    for (size_t i = 0, n = args.size(); i < n; ++i)
        tir_args[i] = checker.deref(expr_builder, args[i]);
    return expr_builder.tuple(loc, tir_args);
}

const tir::Var* TupleExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    if (auto tuple_type = match_type_var<artic::TupleType>(expr_builder.scope, expected)) {
        if (args.size() != tuple_type->args.size()) {
            checker.bad_arguments(loc, "tuple expression", args.size(), tuple_type->args.size());
            return b.error_value(expected);
        }
        SmallArray<const artic::ValueVar*> tir_args(args.size());
        for (size_t i = 0, n = args.size(); i < n; ++i)
            tir_args[i] = checker.coerce(expr_builder, &*args[i], tuple_type->args[i]);
        return expr_builder.tuple(loc, tir_args);
    }
    checker.incompatible_type(loc, "tuple expression", expected);
    return b.error_value(expected);
}

const tir::Var* ArrayExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    auto agg_t = checker.infer_array(expr_builder, loc, "array expression", elems.size(), is_simd, [&] {
        auto elem_type = checker.deref(expr_builder, elems.front())->type();
        for (size_t i = 1, n = elems.size(); i < n; ++i)
            checker.coerce(expr_builder, &*elems[i], elem_type);
        return elem_type;
    });
    if (match_type_var<TypeError>(expr_builder.scope, agg_t))
        return b.error_value(agg_t);
    Array<const ValueVar*> ops(elems.size());
    for (size_t i = 0, n = elems.size(); i < n; ++i)
        ops[i] = elems[i]->value;
    return expr_builder.agg(loc, agg_t, ops);
}

const tir::Var* ArrayExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    auto agg_t = checker.check_array(expr_builder, loc, "array expression",
        expected, elems.size(), is_simd, [&] (auto elem_type) {
        for (auto& elem : elems)
            checker.coerce(expr_builder, &*elem, elem_type);
    });
    if (match_type_var<TypeError>(expr_builder.scope, agg_t))
        return b.error_value(expected);
    Array<const ValueVar*> ops(elems.size());
    for (size_t i = 0, n = elems.size(); i < n; ++i)
        ops[i] = elems[i]->value;
    return expr_builder.agg(loc, agg_t, ops);
}

const tir::Var* RepeatArrayExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    auto elem = checker.deref(expr_builder, this->elem);
    auto is_prim_type = match_type_var<tir::PrimType>(expr_builder.scope, elem->type());
    auto is_ptr_type = match_type_var<tir::PtrType>(expr_builder.scope, elem->type());
    if (is_simd && !(is_prim_type|| is_ptr_type)) {
        checker.invalid_simd(loc, elem->type());
        return b.error_value();
    }

    if (std::holds_alternative<ast::Path>(size)) {
        auto &path = std::get<ast::Path>(size);
        auto value = path.infer(checker, expr_builder, NodeKind::Value)->as<ValueVar>();
        size = checker.resolve_integer_constant(expr_builder.scope, path.loc, value, &path, "repeat array expression size");
    }

    return expr_builder.repeat(loc, b.sized_array_type(elem->type(), std::get<size_t>(size), is_simd), elem);
}

const tir::Var* RepeatArrayExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    if (std::holds_alternative<ast::Path>(size)) {
        auto &path = std::get<ast::Path>(size);
        auto value = path.infer(checker, expr_builder, NodeKind::Value)->as<ValueVar>();
        size = checker.resolve_integer_constant(expr_builder.scope, path.loc, value, &path, "repeat array expression size");
    }

    auto type = checker.check_array(expr_builder, loc, "array expression",
        expected, std::get<size_t>(size), is_simd, [&] (auto elem_type) {
        checker.coerce(expr_builder, &*elem, elem_type);
    });
    if (match_type_var<TypeError>(expr_builder.scope, type))
        return b.error_value(expected);
    assert(elem->value);
    return expr_builder.repeat(loc, type, elem->value);
}

const tir::Var* FnExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    Builder& b = expr_builder;
    auto fn = infer_function(checker, expr_builder);
    if (!fn)
        return b.error_value();
    // if (decl)
    //     return b.schedule_value(fn, decl->id);
    assert(!decl);
    // TODO: id for IR debugging
    return b.as<ExprBuilder>()->bind_value(fn);
}

const tir::Function* FnExpr::infer_function(TypeChecker& checker, Builder& b) {
    codom = ret_type ? checker.infer_type(b.enclosing_let_rec(), *ret_type) : nullptr;
    auto param = b.value_var(Identifier { this->param->loc, "param" }, checker.infer_ptrn(b.enclosing_let_rec(), *this->param));
    checker.check_refutability(*this->param, true);

    AbstractBuilder fn_builder(b, "fnexpr_abs");
    fn_builder.register_var(param);

    std::optional<ValueExpr> body;
    if (this->body) {
        body = checker.build_fn_body(fn_builder, param, *this, codom);
        codom = as_value(*body)->type();
    }
    if (!codom) {
        checker.cannot_infer(loc, "function");
        return nullptr;
    }
    auto fn = b.unsafe().function(loc, param, fn_builder.scope, codom, decl);
    if (body)
        fn->set_body(fn_builder, *body);
    if (filter)
        fn->set_filter(fn_builder, checker.build_fn_filter(fn_builder, param, *this));
    return fn;
}

const tir::Var* FnExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const TypeVar* expected) {
    Builder& b = expr_builder;
    auto fn = check_function(checker, expr_builder, expected);
    if (!fn)
        return b.error_value(expected);
    // if (decl)
    //     return b.schedule_value(fn, decl->id);
    assert(!decl);
    return b.as<ExprBuilder>()->bind_value(fn);
}

const tir::Function* FnExpr::check_function(TypeChecker& checker, Builder& b, const artic::TypeVar* expected) {
    auto fn_t = match_type_var<tir::FnType>(b.scope, expected);
    if (!fn_t) {
        checker.incompatible_type(loc, "function", expected);
        return nullptr;
    }
    auto dom = fn_t->dom;
    this->codom = fn_t->codom;

    auto param_type = checker.check_ptrn(b.enclosing_let_rec(), *param, dom);
    checker.check_refutability(*this->param, true);
    auto param = b.value_var(Identifier { this->param->loc, "param" }, param_type);

    auto body_type = ret_type ? checker.infer_type(b.enclosing_let_rec(), *ret_type) : codom;
    if (body_type != codom) {
        assert(ret_type);
        checker.incompatible_types(ret_type->loc, body_type, codom, "return type");
        return nullptr;
    }

    AbstractBuilder fn_builder(b, "fnexpr_abs");
    fn_builder.register_var(param);

    auto fn = b.unsafe().function(loc, param, fn_builder.scope, codom, nullptr);
    if (this->body)
        fn->set_body(fn_builder, checker.build_fn_body(fn_builder, param, *this, codom));
    if (filter)
        fn->set_filter(fn_builder, checker.build_fn_filter(fn_builder, param, *this));
    return fn;
}

const tir::Var* BlockExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    if (stmts.empty())
        return expr_builder.unit();

    return checker.build_block(expr_builder, *this, nullptr, 0);
}

const tir::Var* BlockExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    if (stmts.empty()) {
        if (!is_unit_type(expected)) {
            checker.incompatible_type(loc, "empty block expression", expected);
            return expr_builder.error_value();
        }
        return expr_builder.unit();
    }

    return checker.build_block(expr_builder, *this, expected, 0);
}

static inline PathExpr* callee_path(Expr* expr) {
    if (auto filter_expr = expr->isa<FilterExpr>())
        expr = filter_expr->expr.get();
    return expr->isa<PathExpr>();
}

const tir::Var* CallExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    // Perform type argument inference when possible
    if (auto path_expr = callee_path(callee.get())) {
        Path::FnCallInferenceContext fn_call_inference_context {
            .arg = arg,
            .callsite_builder = expr_builder,
            .ret_type = expected,
        };
        path_expr->value = path_expr->path.infer(checker, expr_builder, NodeKind::Value, fn_call_inference_context)->as<ValueVar>();
    }

    auto [ref_type, callee_type] = remove_ref(expr_builder.scope, checker.infer_expr(expr_builder, *callee)->type());
    if (auto fn_type = match_type_var<artic::FnType>(expr_builder.scope, callee_type)) {
        return expr_builder.call(loc, checker.coerce(expr_builder, &*callee, callee_type), checker.coerce(expr_builder, &*arg, fn_type->dom));
    } else {
        // Accept pointers to arrays
        auto ptr_type = match_type_var<artic::PtrType>(expr_builder.scope, callee_type);
        if (ptr_type) {
            // Create an implicit cast from the reference type to
            // a pointer type, so as to de-reference the reference.
            if (ref_type)
                checker.coerce(expr_builder, &*callee, callee_type);
            callee_type = ptr_type->pointee;
        }
        if (auto array_type = match_type_var<artic::ArrayType>(expr_builder.scope, callee_type)) {
            auto idx = checker.deref(expr_builder, arg);
            auto index_type = idx->type();
            if (!is_int_type(index_type)) {
                checker.type_expected(arg->loc, index_type, "integer type");
                return expr_builder.error_value();
            }
            return ref_type || ptr_type
                ? expr_builder.proj(loc, callee->value, idx)
                : expr_builder.extract(loc, callee->value, idx);
        } else {
            checker.type_expected(callee->loc, callee_type, "function, array or constructor");
            return expr_builder.error_value();
        }
    }
}

const tir::Var* CallExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return check(checker, expr_builder, nullptr);
}

const tir::Var* ProjExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    auto [ref_type, expr_type_var] = remove_ref(expr_builder.scope, checker.infer_expr(expr_builder, *expr)->type());
    auto ptr_type = match_type_var<tir::PtrType>(expr_builder.scope, expr_type_var);
    if (ptr_type) {
        // Must dereference references to pointers, such that the pointer offset is computed on the
        // pointer, not on the reference to the pointer (references and pointers are both emitted as
        // pointers).
        if (ref_type)
            checker.deref(expr_builder, expr);
        expr_type_var = ptr_type->pointee;
    }

    const artic::Type* result_type = nullptr;
    auto [_, struct_type, _2] = match_type_app_unapplied<StructType>(expr_builder.scope, expr_type_var);
    if (std::holds_alternative<Identifier>(field)) {
        // Regular field expressions using identifiers
        if (!struct_type) {
            checker.type_expected(expr->loc, expr_type_var, "structure");
            return b.error_value();
        }
        auto& field_name = std::get<Identifier>(field).name;
        if (auto index = struct_type->find_member(field_name)) {
            this->index = *index;
            result_type = member_type(b, expr_type_var, *index);
        } else {
            checker.unknown_member(loc, struct_type, field_name);
            return b.error_value();
        }
    } else {
        // Tuple index expression
        auto tuple_type = match_type_var<artic::TupleType>(expr_builder.scope, expr_type_var);
        if (!tuple_type && (!struct_type || !struct_type->is_tuple_like())) {
            checker.type_expected(expr->loc, expr_type_var, "tuple or tuple-like structure");
            return b.error_value();
        }
        index = std::get<size_t>(field);
        size_t member_count = tuple_type ? tuple_type->args.size() : struct_type->member_count();
        if (index >= member_count) {
            checker.error(loc, "invalid tuple element index '{}'", index);
            return b.type_error();
        }
        result_type = tuple_type ? tuple_type->args[index] : member_type(b, expr_type_var, index);
    }

    auto idx = b.typed_literal(artic::Literal(uint64_t(index)), b.prim_type(ast::PrimType::U64));

    return ref_type || ptr_type
        ? expr_builder.proj(loc, expr->value, idx)
        : expr_builder.extract(loc, expr->value, idx);
}

inline const LiteralExpr* is_untyped_int_or_float_literal(const Expr* expr) {
    // Detect integer or floating point literals whose type is not annotated.
    // This code also accepts block expressions containing a literal and
    // unary +/- operators.
    while (true) {
        if (auto unary_expr = expr->isa<UnaryExpr>()) {
            if (unary_expr->tag != UnaryExpr::Plus && unary_expr->tag != UnaryExpr::Minus)
                return nullptr;
            expr = unary_expr->arg.get();
        } else if (auto block_expr = expr->isa<BlockExpr>()) {
            if (block_expr->last_semi || block_expr->stmts.size() != 1 || !block_expr->stmts[0]->isa<ExprStmt>())
                return nullptr;
            expr = block_expr->stmts[0]->as<ExprStmt>()->expr.get();
        } else {
            break;
        }
    }
    if (auto literal_expr = expr->isa<LiteralExpr>(); literal_expr &&
        (literal_expr->lit.is_integer() || literal_expr->lit.is_double()))
        return literal_expr;
    return nullptr;
}

const tir::Var* IfExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    if (cond)
        checker.coerce(expr_builder, &*cond, b.bool_type());
    else {
        checker.infer_ptrn_expr_together(expr_builder, *ptrn, expr);
        checker.check_refutability(*ptrn, false);
    }

    const ValueVar* arg = expr ? checker.deref(expr_builder, expr) : nullptr;
    return checker.build_if(expr_builder, *this, [&](const auto& set_yield_type, ExprBuilder& true_builder, ExprBuilder& else_builder) -> void {
        if (arg) {
            checker.bind_ptrn_params(b, true_builder, *ptrn, arg);
        }

        if (if_false) {
            // In general, we need to find the join of the type of the two branches.
            // However, since that requires to infer both branches, we would default
            // literals (to i32 for integers and f64 for floating-point ones), so we
            // try to be a bit more clever in the case where one of the branches is
            // just a literal and the type of the other branch is an integer or
            // floating-point type. For instance:
            //
            // if x { 1 } else { u }
            // if x { 1.0 } else { u }
            // if x { 1.0 } else { 1 }
            // if x { 1 } else { 1.0 }
            //
            // where u has a known (integer or floating-point) type.
            auto lit_true = is_untyped_int_or_float_literal(if_true.get());
            auto lit_false = is_untyped_int_or_float_literal(if_false.get());
            if (lit_true && lit_false) {
                if (lit_true->lit.is_double()) {
                    auto true_lit_value = checker.deref(true_builder, if_true);
                    checker.coerce(else_builder, &*if_false, true_lit_value->type());
                } else {
                    auto else_lit_value = checker.deref(else_builder, if_false);
                    checker.coerce(true_builder, &*if_true, else_lit_value->type());
                }
            } else if (lit_true) {
                auto if_false_type = checker.deref(else_builder, if_false)->type();
                if (is_int_or_float_type(if_false_type))
                    checker.coerce(true_builder, &*if_true, if_false_type);
            } else if (lit_false) {
                auto if_true_type = checker.deref(true_builder, if_true)->type();
                if (is_int_or_float_type(if_true_type))
                    checker.coerce(else_builder, &*if_false, if_true_type);
            }
            set_yield_type(checker.join(b, if_true, if_false, true_builder, else_builder));
        } else
            set_yield_type(checker.coerce(true_builder, &*if_true, b.unit_type())->type());
    });
}

const tir::Var* IfExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    if (cond)
        checker.coerce(expr_builder, &*cond, b.bool_type());
    else {
        checker.infer_ptrn_expr_together(expr_builder, *ptrn, expr);
        checker.check_refutability(*ptrn, false);
    }

    const ValueVar* arg = expr ? checker.deref(expr_builder, expr) : nullptr;
    return checker.build_if(expr_builder, *this, [&](const auto& set_yield_type, ExprBuilder& true_builder, ExprBuilder& else_builder) {
        set_yield_type(expected);
        if (arg) {
            checker.bind_ptrn_params(b, true_builder, *ptrn, arg);
        }

        if (if_false) {
            checker.coerce(true_builder, &*if_true, expected);
            checker.coerce(else_builder, &*if_false, expected);
        } else {
            checker.coerce(true_builder, &*if_true, b.unit_type());
            checker.coerce(true_builder, &*if_true, expected);
        }
    });
}

const tir::Var* MatchExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return check(checker, expr_builder, nullptr);
}

const tir::Var* MatchExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto& b = expr_builder.enclosing_let_rec();
    auto arg = checker.deref(expr_builder, this->arg);
    const TypeVar* type = expected;

    auto yield_fn_type = b.type_var(Identifier { loc, "match_yield_t" });
    b.tie_var(yield_fn_type);
    if (expected)
        b.bind(yield_fn_type, b.fn_type(type, b.no_ret_type()));
    // auto yield_fn_type = checker.builder().fn_type(yield_type, checker.builder().no_ret_type());
    auto yield_param = b.value_var(Identifier { loc, "match_yield" }, yield_fn_type);
    auto control_fn = checker.build_fn(expr_builder, loc, yield_param, [&](auto& ctrl_builder) -> ValueExpr {
        std::vector<Match::Case> cases;
        for (auto& case_ : this->cases) {
            checker.check_ptrn(b, *case_->ptrn, arg->type());
            const Match::Ptrn* match_ptrn = nullptr;
            auto fn = checker.build_fn(ctrl_builder, case_->loc, ctrl_builder.value_var(std::nullopt, b.unit_type()), [&](auto& case_builder) {
                ExprBuilder case_expr_builder(case_builder, loc, "case_expr");
                match_ptrn = checker.convert_ptrn(b, *case_->ptrn);
                checker.bind_ptrn_params(b, expr_builder, *case_->ptrn, arg);
                auto body = type ? checker.coerce(case_expr_builder, &*case_->expr, type) : checker.deref(case_expr_builder, case_->expr);
                if (!type) {
                    type = body->type();
                    b.bind(yield_fn_type, b.fn_type(type, b.no_ret_type()));
                }
                return case_expr_builder.finish(case_->loc, case_expr_builder.call(case_->loc, yield_param, body));
            });
            cases.emplace_back(&case_->loc, match_ptrn, fn);
        }

        ExprBuilder tmp_builder(ctrl_builder, loc, "match_expr");
        return tmp_builder.finish_match(loc, arg, std::move(cases));
    });
    return expr_builder.control(loc, control_fn);
}

const tir::Var* WhileExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    TypeChecker::InnerLoopBuilderFn make_inner = [&](Builder& inner_builder, const TypeChecker::SetTypeFn& set_continue_type, const ValueVar* continue_param, const ValueVar* _) -> ValueExpr {
        set_continue_type(b.unit_type());
        return checker.yield_expr_scope(inner_builder, loc, [&](ExprBuilder& loop_expr_builder) -> ValueExpr {
            const ValueVar* cond = nullptr;
            const ValueVar* arg = nullptr;
            if (this->cond)
                cond = checker.coerce(loop_expr_builder, &*this->cond, b.bool_type());
            else {
                checker.infer_ptrn_expr_together(loop_expr_builder, *ptrn, expr);
                checker.check_refutability(*ptrn, false);

                arg = checker.deref(loop_expr_builder, expr);
            }

            const Function* if_loop = checker.build_fn(loop_expr_builder,  loc, b.value_var(Identifier { loc, "_" }, b.unit_type()), [&](auto& if_loop_builder) -> ValueExpr {
                return checker.with_expr_scope(if_loop_builder, loc, [&](auto& if_loop_expr_builder) -> ValueExpr {
                    if (arg)
                        checker.bind_ptrn_params(b, if_loop_expr_builder, *ptrn, arg);
                    // Using infer mode here would cause the type system to allow code such as: while true { break }
                    checker.coerce(if_loop_expr_builder, &*body, b.unit_type());
                    // After the body, default to calling the head
                    return if_loop_expr_builder.finish_tailcall(body->loc, continue_, b.unit());
                });
            });
            const Function* if_dont_loop = checker.build_fn(loop_expr_builder, loc, b.value_var(Identifier { loc, "_" }, b.unit_type()), [&](auto& if_dont_loop_builder) -> ValueExpr {
                // just get outta there
                ExprBuilder tmp_builder(if_dont_loop_builder, loc, "while_else_expr");
                return tmp_builder.finish_tailcall(loc, break_, b.unit());
            });

            if (ptrn) {
                std::vector<Match::Case> cases;
                cases.push_back(Match::Case {
                    .ptrn = checker.convert_ptrn(b, *ptrn),
                    .branch = if_loop,
                });
                cases.push_back(Match::Case {
                    .ptrn = b.unsafe().trivial_match_ptrn(arg->type()),
                    .branch = if_dont_loop,
                });
                ExprBuilder tmp_builder(loop_expr_builder, loc, "tmp_match_while_inner");
                return tmp_builder.finish_match(loc, arg, std::move(cases));
            }

            ExprBuilder tmp_builder(loop_expr_builder, loc, "tmp_branch_while_inner");
            return tmp_builder.finish_branch(loc, cond, if_loop, if_dont_loop);
        });
    };
    TypeChecker::LoopBuilderFn make_loop = [&](auto& loop_builder, const auto& set_break_type, const auto& inner_maker) -> ValueExpr {
        set_break_type(b.unit_type());

        LetRecBuilder rec_builder(loop_builder, "loop_outer_scope");
        auto head_fn_type = b.fn_type(b.unit_type(), b.no_ret_type());
        auto head_fn_var = b.value_var(ast::Identifier { loc, "while_head" }, head_fn_type);
        rec_builder.reserve_bind(head_fn_var);

        auto wrapped_body = rec_builder.maybe_schedule_value(inner_maker(rec_builder, b.unit_type(), make_inner));
        auto head_fn = checker.build_fn(rec_builder, loc, b.value_var(ast::Identifier { loc, "_" }, b.unit_type()), [&](auto& head_fn_builder) -> ValueExpr {
            return checker.with_expr_scope(head_fn_builder, loc, [&](auto& head_fn_expr_builder) -> ValueExpr {
                head_fn_expr_builder.call(loc, wrapped_body, b.unit());
                return head_fn_expr_builder.finish_tailcall(loc, head_fn_var, b.unit());
            });
        });

        rec_builder.bind(head_fn_var, head_fn);

        ExprBuilder tmp_builder(rec_builder, loc, "tmp_branch_while_outer");
        return rec_builder.finish_value(tmp_builder.finish_tailcall(loc, head_fn_var, b.unit()));
    };
    return checker.build_loop(expr_builder, *this, "while", make_loop);
}

const tir::Var* ForExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    if (auto path_expr = callee_path(generator.get())) {
        Path::FnCallInferenceContext fn_call_inference_context = {
            .arg = *reinterpret_cast<Ptr<Expr>*>(&body),
            .callsite_builder = expr_builder,
            .ret_type = nullptr,
        };
        path_expr->value = path_expr->path.infer(checker, expr_builder, NodeKind::Value, fn_call_inference_context)->as<ValueVar>();
    }

    auto [ref_type, callee_type] = remove_ref(expr_builder.scope, checker.infer_expr(expr_builder, *generator)->type());
    if (auto generator_type = match_type_var<tir::FnType>(expr_builder.scope, callee_type)) {
        auto body_type = match_type_var<tir::FnType>(expr_builder.scope, generator_type->dom);
        auto generator_loop_type = match_type_var<tir::FnType>(expr_builder.scope, generator_type->codom);
        if (body_type && generator_loop_type) {
            return checker.build_loop(expr_builder, *this, "for", [&](Builder& outer_loop_builder, const TypeChecker::SetTypeFn& set_break_type, const TypeChecker::BuildInnerLoopFn& make_body) -> ValueExpr {
                set_break_type(generator_loop_type->codom);
                return checker.with_expr_scope(outer_loop_builder, loc, [&](auto& outer_expr_builder) -> ValueExpr {
                    // body + 'continue' escape hatch
                    auto wrapped_body = outer_expr_builder.bind_value(make_body(outer_expr_builder, body_type->dom, [&](Builder& inner_builder, const auto& set_continue_type, const ValueVar* continue_param, auto loop_param) -> ValueExpr {
                        set_continue_type(body_type->codom);
                        return checker.yield_expr_scope(inner_builder, loc, [&](auto& inner_expr_builder) -> const ValueVar* {
                            auto generated = inner_expr_builder.call(loc, checker.coerce(inner_expr_builder, &*this->body, generator_type->dom), loop_param);
                            return inner_expr_builder.call(loc, continue_param, generated);
                        });
                    }));

                    auto generator_loop = outer_expr_builder.call(loc, checker.coerce(outer_expr_builder, &*generator, callee_type), wrapped_body);
                    auto result = outer_expr_builder.call(loc, generator_loop, checker.infer_expr(outer_expr_builder, *generator_args));
                    return outer_expr_builder.finish_tailcall(loc, break_, result);
                });
            });
        } else {
            assert(false);
        }
    }

    assert(false);
    //return checker.infer_value(*call);
}

const tir::Var* BreakExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return loop->break_;
}

const tir::Var* ContinueExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    return loop->continue_;
}

const tir::Var* ReturnExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    if (fn && fn->return_ && fn->codom) {
        return fn->return_;
    }
    checker.error(loc, "cannot infer the type of '{}'", log::keyword_style("return"));
    if (fn)
        checker.note(fn->loc, "try annotating the return type of this function");
    return b.error_value();
}

const tir::Var* UnaryExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    auto [ref_type, arg_type] = remove_ref(expr_builder.scope, checker.infer_expr(expr_builder, *arg)->type());
    if ((!ref_type || !ref_type->is_mut) && (tag == AddrOfMut || is_inc() || is_dec())) {
        checker.mutable_expected(arg->loc);
        return b.error_value();
    }
    if (tag == Plus || tag == Minus || tag == Not || tag == Known || tag == Deref) {
        // Dereference the argument
        checker.coerce(expr_builder, &*arg, arg_type);
    }
    if (tag == Known)
        return expr_builder.unop(loc, tag, arg->value);
    if (tag == Forget) {
        return expr_builder.unop(loc, tag, arg->value);
    }
    if (tag == AddrOf)
        return expr_builder.unop(loc, tag, arg->value);
    if (tag == AddrOfMut) {
        arg->write_to();
        return expr_builder.unop(loc, tag, arg->value);
    }
    if (tag == Deref) {
        if (auto ptr_type = match_type_var<artic::PtrType>(*arg_type->binder, arg_type))
            return expr_builder.unop(loc, tag, arg->value);
        if (checker.should_report_error(arg_type))
            checker.error(loc, "cannot dereference non-pointer type '{}'", *arg_type);
        return b.error_value();
    }
    bool requires_overloaded_impl = false;
    const TypeVar* prim_type = arg_type;
    if (auto elem_type = is_simd_type(arg_type))
        prim_type = elem_type;
    if (!match_type_var<artic::PrimType>(expr_builder.scope, prim_type)) {
        requires_overloaded_impl = true;
        // checker.type_expected(arg->loc, arg_type, "primitive or simd");
        // return b.error_value();
    }
    if (requires_overloaded_impl) {
#define BUILD_OVERLOAD(op_tag, op_name, op_trait, op) \
        else if (tag == Tag::op_tag && checker.core_declarations.op_trait) { \
            auto sig_ctor = checker.infer_mod_decl(**checker.core_declarations.op_trait)->as<CtorVar>(); \
            auto sig = expr_builder.sig_app(sig_ctor, Array<const Var*> { prim_type }); \
            if (sig) { \
                UnifyState us(expr_builder); \
                auto impl = checker.find_valid_impl(loc, sig, us, symbol_table); \
                if (!impl) { \
                    checker.note(loc, "the '{}' operator can be overloaded through an implementation of core::ops::" #op_tag ", but none was available here.", tag_to_string(tag)); \
                } else { \
                    auto fn = expr_builder.mod_value_access(impl, checker.infer_key(#op)); \
                    return expr_builder.call(loc, fn, arg->value ); \
                } \
            } else { \
                checker.note(loc, "the '{}' operator can be overloaded through an implementation of core::ops::" #op_tag ", but that signature was missing from sources.", tag_to_string(tag)); \
            } \
        }
        if (false) {}
        UNARY_OVERLOADS(BUILD_OVERLOAD)
#undef BUILD_OVERLOAD

        checker.error(loc, "no operation '{}' implemented for {}", tag_to_string(tag), *prim_type);
        return b.error_value();
    }

    switch (tag) {
        case Plus:
        case Minus:
            if (!is_int_or_float_type(prim_type)) {
                checker.type_expected(arg->loc, arg_type, "integer or floating-point");
                return b.error_value();
            }
            break;
        case Not:
            if (!is_int_type(prim_type) && !is_bool_type(prim_type)) {
                checker.type_expected(arg->loc, arg_type, "integer or boolean");
                return b.error_value();
            }
            break;
        case PostInc:
        case PostDec:
        case PreInc:
        case PreDec:
            arg->write_to();
            if (!is_int_type(prim_type)) {
                checker.type_expected(arg->loc, arg_type, "integer");
                return b.error_value();
            }
            break;
        default:
            assert(false);
            break;
    }
    return expr_builder.unop(loc, tag, arg->value);
}

const tir::Var* UnaryExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    switch (tag) {
        case Plus:
        case Minus:
            if (is_int_or_float_type(expected))
                checker.coerce(expr_builder, &*arg, expected);
            break;
        case Not:
            if (is_int_type(expected) || is_bool_type(expected))
                checker.coerce(expr_builder, &*arg, expected);
            break;
        default:
            break;
    }
    checker.expect(loc, checker.infer_expr(expr_builder, *this)->type(), expected);
    return value;
}

inline bool is_untyped_literal(const Expr& expr) {
    // Returns true if the given expression is untyped.
    // This allows detection of inference of expressions such as `(2 * 4) + x`, where
    // the type of the left hand side cannot be inferred on its own without knowing the type of `x`.
    if (auto binary_expr = expr.isa<BinaryExpr>(); binary_expr && !binary_expr->has_eq())
        return is_untyped_literal(*binary_expr->left) && is_untyped_literal(*binary_expr->right);
    return is_untyped_int_or_float_literal(&expr);
}

const tir::Var* BinaryExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    const tir::RefType* left_ref = nullptr;
    const tir::TypeVar* left_type   = nullptr;
    const tir::TypeVar* right_type  = nullptr;
    if (is_logic()) {
        auto lhs  = checker.coerce(expr_builder, &*left, b.bool_type());
        auto yield_param = b.value_var(ast::Identifier { loc, tag_to_string(tag) + "_join" }, b.fn_type(b.bool_type(), b.no_ret_type()));
        auto control_fn = checker.build_fn(expr_builder, loc, yield_param, [&](auto& ctrl_fn_builder) -> ValueExpr {
            ExprBuilder ctrl_fn_expr_builder(ctrl_fn_builder, loc, tag_to_string(tag) + "_builder");
            const Function* if_true = checker.build_fn(ctrl_fn_expr_builder, loc, b.value_var(std::nullopt, b.unit_type()), [&](auto& if_true_builder) -> ValueExpr {
                ExprBuilder if_true_expr_builder(if_true_builder, loc, tag_to_string(tag) + "_if_true_builder");
                auto rhs = checker.coerce(if_true_expr_builder, &*right, b.bool_type());
                return if_true_expr_builder.finish_tailcall(loc, yield_param, rhs);
            });
            const Function* if_else = checker.build_fn(ctrl_fn_expr_builder, loc, b.value_var(std::nullopt, b.unit_type()), [&](auto& if_else_builder) -> ValueExpr {
                ExprBuilder if_else_expr_builder(if_else_builder, loc, tag_to_string(tag) + "_if_else_builder");
                return if_else_expr_builder.finish_tailcall(loc, yield_param, b.typed_literal(Literal(tag == LogicOr), b.bool_type()));
            });
            if (tag == LogicOr)
                std::swap(if_true, if_else);
            return ctrl_fn_expr_builder.finish_branch(loc, lhs, if_true, if_else);
        });

        return expr_builder.control(loc, control_fn);
    } else if (!has_eq() && is_untyped_literal(*left)) {
        // Expressions like `1 + x` should be handled by inferring the right-hand side first
        right_type = checker.deref(expr_builder, right)->type();
        if (is_int_or_float_type(right_type)) // but only if the other one turned out to be a int/float scalar!
            left_type = checker.coerce(expr_builder, &*left, right_type)->type();
    } else if (!has_eq() && is_untyped_literal(*right)) {
        // Expressions like `1 + x` should be handled by inferring the left-hand side first
        left_type = checker.deref(expr_builder, left)->type();
        if (is_int_or_float_type(left_type)) // but only if the other one turned out to be a int/float scalar!
            right_type = checker.coerce(expr_builder, &*right, left_type)->type();
    } else if (has_eq()) {
        // assignments require peeling off the reference layer
        std::tie(left_ref, left_type) = remove_ref(expr_builder.scope, checker.infer_expr(expr_builder, *left)->type());
        right_type = checker.coerce(expr_builder, &*right, left_type)->type();
    }

    if (!right_type)
        right_type = checker.deref(expr_builder, right)->type();
    if (!left_type)
        left_type  = checker.deref(expr_builder, left)->type();

    if (tag != Eq) {
        bool requires_overloaded_impl = false;
        const TypeVar* prim_type = left_type;
        if (auto elem_type = is_simd_type(prim_type))
            prim_type = elem_type;
        if (!match_type_var<artic::PrimType>(expr_builder.scope, prim_type)) {
            requires_overloaded_impl = true;
            // checker.type_expected(left->loc, left_type, "primitive or simd");
            // return b.error_value();
        }
        if (requires_overloaded_impl) {
#define BUILD_OVERLOAD(op_tag, op_name, op_trait, op) \
            else if (tag == Tag::op_tag && checker.core_declarations.op_trait) { \
                auto sig_ctor = checker.infer_mod_decl(**checker.core_declarations.op_trait)->as<CtorVar>(); \
                auto sig = expr_builder.sig_app(sig_ctor, Array<const Var*> { left_type, right_type }); \
                if (sig) { \
                    UnifyState us(expr_builder); \
                    auto impl = checker.find_valid_impl(loc, sig, us, symbol_table); \
                    if (!impl) { \
                        checker.note(loc, "the '{}' operator can be overloaded through an implementation of core::ops::" #op_tag ", but none was available here.", tag_to_string(tag)); \
                    } else { \
                        auto fn = expr_builder.mod_value_access(impl, checker.infer_key(#op)); \
                        return expr_builder.call(loc, fn, expr_builder.tuple(loc, Array<const ValueVar*> { left->value, right->value })); \
                    } \
                } else { \
                    checker.note(loc, "the '{}' operator can be overloaded through an implementation of core::ops::" #op_tag ", but that signature was missing from sources.", tag_to_string(tag)); \
                } \
            }
            if (false) {}
            BINARY_OVERLOADS(BUILD_OVERLOAD)
#undef BUILD_OVERLOAD

            checker.error(loc, "no operation '{}' implemented between {} and {}", tag_to_string(tag), *left_type, *right_type);
            return b.error_value();
        }
        switch (remove_eq(tag)) {
            case Add:
            case Sub:
            case Mul:
            case Div:
            case Rem:
            case CmpLT:
            case CmpGT:
            case CmpLE:
            case CmpGE:
                if (!is_int_or_float_type(prim_type)) {
                    checker.type_expected(left->loc, left_type, "integer or floating-point");
                    return b.error_value();
                }
                break;
            case CmpEq:
            case CmpNE:
                break;
            case LShft:
            case RShft:
                if (!is_int_type(prim_type)) {
                    checker.type_expected(left->loc, left_type, "integer");
                    return b.error_value();
                }
                break;
            case LogicAnd:
            case LogicOr:
                // This case has already been handled by the coercion to the bool type above
                break;
            case And:
            case Or:
            case Xor:
                if (!is_int_type(prim_type) && !is_bool_type(prim_type)) {
                    checker.type_expected(left->loc, left_type, "integer or boolean");
                    return b.error_value();
                }
                break;
            default:
                assert(false);
                break;
        }
    }
    if (has_eq()) {
        left->write_to();
        if (!left_ref || !left_ref->is_mut) {
            checker.mutable_expected(left->loc);
            return b.error_value();
        }
        return expr_builder.binop(loc, tag, left->value, right->value);
    }
    checker.coerce(expr_builder, &*left, left_type);
    return expr_builder.binop(loc, tag, left->value, right->value);
}

const tir::Var* BinaryExpr::check(TypeChecker& checker, ExprBuilder& expr_builder, const artic::TypeVar* expected) {
    auto coerce = [&] (const artic::TypeVar* type) {
        checker.coerce(expr_builder, &*left, type);
        checker.coerce(expr_builder, &*right, type);
    };
    switch (tag) {
        case Add:
        case Sub:
        case Mul:
        case Div:
        case Rem:
            if (is_int_or_float_type(expected))
                coerce(expected);
            break;
        case LShft:
        case RShft:
            if (is_int_type(expected))
                coerce(expected);
            break;
        case And:
        case Or:
        case Xor:
            if (is_int_type(expected) || is_bool_type(expected))
                coerce(expected);
            break;
        default:
            break;
    }
    checker.expect(loc, checker.infer_expr(expr_builder, *this)->type(), expected);
    return value;
}

const tir::Var* FilterExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    checker.check_filter(expr_builder, *filter);
    return checker.infer_expr(expr_builder, *expr);
}

const tir::Var* CastExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    auto& b = expr_builder.enclosing_let_rec();
    auto expected = checker.infer_type(b, *type);
    auto value = checker.deref(expr_builder, expr);
    auto type = value->type();
    if (type == expected) {
        checker.warn(loc, "cast source and destination types are identical");
        return value;
    }

    bool allow_ptr = false;
    bool allow_int = false;
    bool allow_float = false;
    if (match_type_var<artic::PtrType>(expr_builder.scope, expected)) {
        allow_ptr = true;
        allow_int = true;
    } else if (is_int_type(expected)) {
        allow_ptr = true;
        allow_int = true;
        allow_float = true;
    } else if (is_float_type(expected)) {
        allow_int = true;
        allow_float = true;
    }
    if (allow_ptr && match_type_var<artic::PtrType>(expr_builder.scope, type))
        return expr_builder.cast(loc, value, expected);
    if (allow_int && is_int_type(type))
        return expr_builder.cast(loc, value, expected);
    if (allow_float && is_float_type(type))
        return expr_builder.cast(loc, value, expected);
    checker.invalid_cast(loc, type, expected);
    return b.error_value();
}

inline bool is_acceptable_asm_in_or_out(const artic::TypeVar* type) {
    const Scope& s = *type->binder;
    return match_type_var<artic::PrimType>(s, type) || match_type_var<artic::PtrType>(s, type) || is_simd_type(type);
}

const tir::Var* AsmExpr::infer(TypeChecker& checker, ExprBuilder& expr_builder) {
    Array<Asm::Constr> nouts(outs.size());
    for (size_t i = 0; i < outs.size(); i++) {
        auto& out = outs[i];
        auto inferred = checker.infer_expr(expr_builder, *out.expr);
        auto [ref_type, type] = remove_ref(expr_builder.scope, inferred->type());
        if (!ref_type || !ref_type->is_mut) {
            checker.mutable_expected(out.expr->loc);
            return expr_builder.error_value();
        }
        if (!is_acceptable_asm_in_or_out(type)) {
            checker.type_expected(out.expr->loc, type, "primitive, simd or pointer");
            return expr_builder.error_value();
        }
        out.expr->write_to();
        nouts[i] = Asm::Constr {
            .loc = out.loc,
            .name = out.name,
            .expr = inferred,
        };
    }
    Array<Asm::Constr> nins(ins.size());
    for (size_t i = 0; i < ins.size(); i++) {
        auto& in = ins[i];
        auto inferred = checker.deref(expr_builder, in.expr);
        auto type = inferred->type();
        if (!is_acceptable_asm_in_or_out(type)) {
            checker.type_expected(in.expr->loc, type, "primitive, simd or pointer");
            return expr_builder.error_value();
        }
        nins[i] = Asm::Constr {
            .loc = in.loc,
            .name = in.name,
            .expr = inferred,
        };
    }
    for (auto& opt : opts) {
        if (opt != "volatile" && opt != "alignstack" && opt != "intel") {
            checker.error(loc, "invalid option '{}'", opt);
            expr_builder.type_error();
        }
    }
    return expr_builder.ass(loc, src, nins, nouts, clobs, opts);
}

// Declarations --------------------------------------------------------------------

const tir::Var* TypeParam::build_param(TypeChecker& checker, PolyParamsInfer& poly_params_infer) const {
    auto var = poly_params_infer.base.type_var(id);
    poly_params_infer.frames.back()->add(var);
    return var;
}

const tir::Var* ModParam::build_param(TypeChecker& checker, PolyParamsInfer& poly_params_infer) const {
    auto mod_sig = signature.infer(checker, *poly_params_infer.builder, NodeKind::Signature)->as<SigVar>();
    if (mod_sig->binder == &poly_params_infer.frames.back()->letrec.scope) {
        poly_params_infer.next();
    }
    auto var = poly_params_infer.builder->mod_var(id, mod_sig, implicit);
    poly_params_infer.frames.back()->add(var);
    return var;
}

const tir::Var* PtrnDecl::check(TypeChecker& checker, LetRecBuilder& builder, const artic::TypeVar* expected) {
    return builder.value_var(id, expected);
}

const tir::Var* StaticDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    auto& b = builder.enclosing_let_rec();
    if (!checker.enter_decl(this))
        return b.error_value();
    const artic::TypeVar* value_type = nullptr;
    std::optional<ValueExpr> init_expr;
    if (type) {
        value_type = checker.infer_type(b, *type);
        if (init)
            init_expr = checker.yield_expr_scope(builder, loc, [&](auto& expr_builder) { return checker.coerce(expr_builder, &*init, value_type); });
    } else if (init) {
        init_expr = checker.yield_expr_scope(builder, loc, [&](auto& expr_builder) { return checker.deref(expr_builder, init); });
        value_type = as_value(*init_expr)->type();
    } else {
        checker.cannot_infer(loc, "static variable");
        var = b.error_value();
        return var;
    }
    if (init && !init->is_constant())
        checker.error(init->loc, "only constants are allowed as static variable initializers");
    for (auto child : this->others) {
        if(child->type) {
            auto other_type = checker.infer_type(b, *child->type);
            checker.expect(child->type->loc, other_type, value_type);
        }
    }
    checker.exit_decl(this);
    auto global = builder.unsafe().global_variable(loc, value_type, is_mut, std::move(init_expr), this);
    checker.infer_global_attrs(this, global);
    var = b.schedule_value(global);
    return var;
}

const tir::Var* FnDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    if (!checker.enter_decl(this))
        return builder.type_error();

    auto infer_poly_params = checker.infer_poly_params(builder, this->poly_params);
    return checker.maybe_polymorphic(builder, loc, false, id, infer_poly_params, NodeKind::Value, [&](auto& builder, auto& self, auto& set_head) -> const Var* {
        const Function* tir_fn = nullptr;
        if (fn->ret_type) {
            auto param_type = checker.infer_ptrn(builder, *fn->param);
            fn->codom = checker.infer_type(builder, *fn->ret_type);

            checker.check_refutability(*fn->param, true);
            const ValueVar* param = builder.value_var(Identifier { fn->param->loc, "param" }, param_type);
            auto fn_type = builder.fn_type(param->type(), fn->codom);
            auto var = builder.value_var(id, fn_type);
            builder.tie_var(var);
            set_head(var);
            this->var = self;

            AbstractBuilder fn_builder(builder, "fndecl_abs");
            fn_builder.register_var(param);
            tir_fn = builder.unsafe().function(loc, param, fn_builder.scope, fn->codom, this);

            if (fn->ret_type && fn->body) {
                tir_fn->set_body(builder, checker.build_fn_body(fn_builder, param, *fn, fn->codom));
            }
            if (fn->filter)
                tir_fn->set_filter(builder, checker.build_fn_filter(fn_builder, param, *fn));

            builder.bind(var, tir_fn);
            checker.infer_fn_attrs(this, tir_fn, fn_builder);

            checker.exit_decl(this);
            return var;
        } else {
            auto fn_type_var = builder.type_var(ast::Identifier { Loc(), id.name + "_return_t" });
            builder.tie_var(fn_type_var);
            auto var = builder.value_var(id, fn_type_var);
            builder.tie_var(var);
            set_head(var);
            this->var = self;
            tir_fn = fn->infer_function(checker, builder);
            builder.bind(fn_type_var, tir_fn->type());
            builder.bind(var, tir_fn);
            checker.infer_fn_attrs(this, tir_fn, builder /* TODO: this isn't the right builder... */);
            // var = checker.builder().param(id, tir_fn->type());

            checker.exit_decl(this);
            return var;
        }
    });
}

const tir::Var* FnDecl::check(TypeChecker& checker, LetRecBuilder& builder, [[maybe_unused]] const artic::TypeVar* expected) {
    // Inside a block expression, statements are expected to type as (),
    // so we ignore the expected type here.
    assert(expected == builder.unit_type());
    return infer(checker, builder);
}

const tir::Var* FieldDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    auto field_type = checker.infer_type(builder, *type);
    if (init) {
        auto fn = checker.build_fn(builder, loc, builder.value_var(std::nullopt, builder.unit_type()), [&](AbstractBuilder& fn_builder) -> ValueExpr {
            return checker.yield_expr_scope(fn_builder, loc, [&](ExprBuilder& eb) { return checker.coerce(eb, &*init, field_type); });
        });
        default_value_fn = builder.value_var(id, fn->type());
        builder.bind(default_value_fn, fn);
        if (!init->is_constant())
            checker.error(init->loc, "only constants are allowed as default field values");
    }
    return field_type;
}

const tir::Var* StructDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    if (!checker.enter_decl(this))
        return builder.type_error();

    auto poly_params_infer = checker.infer_poly_params(builder, this->poly_params);
    return checker.maybe_polymorphic(builder, loc, false, id, poly_params_infer, NodeKind::Type, [&](auto& builder, auto& self, auto& set_head) -> const Var* {
        auto struct_type = builder.unsafe().struct_type(loc, this);
        auto var = builder.type_var(id);
        builder.tie_var(var);
        set_head(var);
        this->var = self;
        this->builder = &builder;
        for (auto& field : fields)
            struct_type->members.push_back(checker.infer_field(*field));
        struct_type->validate();
        builder.bind(var, struct_type);
        checker.nominal_types_.insert(var);
        checker.exit_decl(this);
        return var;
    });
}

struct ShadowPolyParamsHelper {
    TypeChecker& checker;
    const Ptr<PolyParamList>& list;

    std::optional<Array<const Var*>> old_vars;
    std::unique_ptr<PolyParamsInfer> new_stuff;

    ShadowPolyParamsHelper(TypeChecker& checker, LetRecBuilder& b, const Ptr<PolyParamList>& list/*, const std::unique_ptr<PolyParamsInfer>& prev*/) : checker(checker), list(list) {
        if (list) {
            //old_vars = prev->as_args();
            old_vars = Array<const Var*>(list->params.size());
            for (size_t i = 0; i < list->params.size(); i++) {
                (*old_vars)[i] = list->params[i]->var;
                list->params[i]->var = nullptr;
            }
            new_stuff = checker.infer_poly_params(b, list);
            auto new_vars = new_stuff->as_args();
            for (size_t i = 0, n = list->params.size(); i < n; ++i) {
                list->params[i]->var = (new_vars)[i];
            }
        }
    }

    ~ShadowPolyParamsHelper() {
        if (list) {
            for (size_t i = 0, n = list->params.size(); i < n; ++i) {
                list->params[i]->var = (*old_vars)[i];
            }
        }
    }
};

const Var* StructDecl::ctor_or_default_value(TypeChecker& checker) const {
    if (ctor_or_default_value_)
        return ctor_or_default_value_;
    assert(enclosing_module);
    auto& builder = *enclosing_module->infer_decls_in_this_builder;

    size_t member_count = fields.size();

    ShadowPolyParamsHelper poly_shadow_helper(checker, builder, poly_params);
    auto& poly_params_infer = poly_shadow_helper.new_stuff;
    ctor_or_default_value_ = checker.maybe_polymorphic(builder, loc, false, id, poly_params_infer, NodeKind::Value, [&](auto& builder, auto& selff, auto& set_head) -> const Var* {
        const TypeVar* self_type;
        if (poly_params_infer) {
            self_type = builder.type_app(var->as<CtorVar>(), poly_params_infer->as_args());
        }
        else
            self_type = var->as<TypeVar>();

        if (member_count > 0) {
            SmallArray<const artic::TypeVar*> tuple_args(member_count);
            for (size_t i = 0, n = member_count; i < n; ++i) {
                tuple_args[i] = member_type(builder, self_type, i);
            }
            auto dom = member_count == 1
                       ? tuple_args.front()
                       : builder.tuple_type(tuple_args);
            auto param = builder.value_var(Identifier { loc, "param" }, dom);

            AbstractBuilder fn_builder(builder, "generated_struct_ctor_abs");
            fn_builder.register_var(param);

            auto fn = builder.unsafe().function(loc, param, fn_builder.scope, self_type, nullptr);
            fn->set_body(fn_builder, checker.yield_expr_scope(fn_builder, loc, [&](ExprBuilder& expr_builder) -> ValueExpr {
                if (member_count == 1) {
                    Array<const ValueVar*> args = { param };
                    return expr_builder.agg(loc, self_type, args);
                }
                Array<const ValueVar*> args(member_count);
                for (size_t i = 0, n = member_count; i < n; ++i) {
                    auto idx = expr_builder.enclosing_let_rec().typed_literal(Literal(uint64_t(i)), expr_builder.enclosing_let_rec().prim_type( ast::PrimType::U64));
                    args[i] = expr_builder.extract(loc, param, idx);
                }
                return expr_builder.agg(loc, self_type, args);
            }));
            return builder.schedule_value(fn);
        } else {
            return builder.agg(loc, self_type, {});
        }
    });
    return ctor_or_default_value_;
}

const tir::Var* OptionDecl::infer(TypeChecker& checker, LetRecBuilder& parent_builder, std::unique_ptr<PolyParamsInfer>& parent_poly) {
    // we don't want the upcoming definitions to end up enclosed in the enum itself
    assert(parent->enclosing_module);
    checker.enter_decl(this);

    if (param) {
        auto option_type = checker.infer_type(parent_builder, *param);
        checker.exit_decl(this);
        return option_type;
    }
    else if (has_fields) {
        // for struct-like record options, we actually make a sibling definition next to the enum, not inside it!
        auto& parent_sibling_builder = *parent->enclosing_module->infer_decls_in_this_builder;

        ShadowPolyParamsHelper poly_shadow_helper(checker, parent_sibling_builder, parent->poly_params);
        struct_type = checker.maybe_polymorphic(parent_sibling_builder, loc, true, id, poly_shadow_helper.new_stuff, NodeKind::Type, [&](auto& builder, auto& self, auto& set_head) -> const Var* {
            auto struct_type = builder.unsafe().struct_type(loc, this);
            auto var = builder.type_var(id);
            builder.tie_var(var);
            set_head(var);
            this->var = self;
            this->builder = &builder;
            for (auto& field : fields)
                struct_type->members.push_back(checker.infer_field(*field));
            struct_type->validate();
            builder.bind(var, struct_type);
            checker.exit_decl(this);
            return var;
        });
        return struct_type;
    } else {
        return parent_builder.unit_type();
    }
}

const tir::Var* EnumDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    if (!checker.enter_decl(this))
        return builder.type_error();

    auto poly_params_infer = checker.infer_poly_params(builder, this->poly_params);
    auto var = checker.maybe_polymorphic(builder, loc, false, id, poly_params_infer, NodeKind::Type, [&](auto& builder, auto& self, auto& set_head) -> const Var* {
        auto enum_type = builder.unsafe().enum_type(loc, this);
        auto var = builder.type_var(id);
        builder.tie_var(var);
        set_head(var);
        this->var = self;
        this->builder = &builder;
        for (auto& option : options) {
            auto option_type_or_ctor = checker.infer_option(*option, poly_params_infer);
            const TypeVar* option_type = option_type_or_ctor->isa<TypeVar>();
            if (!option_type) {
                option_type = builder.type_app(option_type_or_ctor->as<CtorVar>(), poly_params_infer->as_args());
            }
            enum_type->members.push_back(option_type);
        }
        enum_type->validate();
        builder.bind(var, enum_type);
        checker.nominal_types_.insert(var);
        checker.exit_decl(this);
        return var;
    });
    return var;
}

const Var* OptionDecl::ctor_or_default_value(TypeChecker& checker) const {
    if (ctor_or_default_value_)
        return ctor_or_default_value_;
    assert(parent->enclosing_module);
    auto& builder = *parent->enclosing_module->infer_decls_in_this_builder;

    assert(!struct_type);

    ShadowPolyParamsHelper poly_shadow_helper(checker, builder, parent->poly_params);
    auto& poly_params_infer = poly_shadow_helper.new_stuff;
    return ctor_or_default_value_ = checker.maybe_polymorphic(builder, loc, false, id, poly_params_infer, NodeKind::Value, [&](auto& builder, auto& selff, auto& set_head) -> const Var* {
        const TypeVar* self_type;
        if (poly_params_infer) {
            // Array<const tir::Var*> args(params->size());
            // for (size_t i = 0; i < params->size(); i++) {
            //     args[i] = (*params)[i];
            // }
            self_type = builder.type_app(parent->var->as<CtorVar>(), poly_params_infer->as_args());
        }
        else
            self_type = parent->var->as<TypeVar>();

        auto type = member_type(builder, self_type, index);
        if (type != builder.unit_type()) {
            auto param = builder.value_var(Identifier { loc, "param" }, type);

            AbstractBuilder fn_builder(builder, "generated_enum_ctor_abs");
            fn_builder.register_var(param);

            auto fn = builder.unsafe().function(loc, param, fn_builder.scope, self_type, nullptr);
            fn->set_body(fn_builder, checker.yield_expr_scope(fn_builder, loc, [&](ExprBuilder& expr_builder) -> ValueExpr {
                return expr_builder.variant(loc, self_type, index, param);
            }));
            return builder.schedule_value(fn);
        } else {
            return builder.variant(loc, self_type, index, builder.unit());
        }
    });
}

const tir::Var* TypeDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    if (!checker.enter_decl(this))
        return builder.type_error();

    auto poly_params_infer = checker.infer_poly_params(builder, this->poly_params);
    auto outer_var = checker.maybe_polymorphic(builder, loc, true, id, poly_params_infer, NodeKind::Type, [&](auto& builder, auto& self, auto& set_head) -> const Var* {
        // auto var = builder.type_var(id);
        // set_head(var);
        // this->var = self;
        if (aliased_type) {
            //builder.tie_var(var);
            auto rhs_type = checker.infer_type(builder, *aliased_type);
            //builder.bind(var, rhs_type);
            return rhs_type;
        } else {
            assert(enclosing_module);
            auto var = builder.type_var(id);
            enclosing_module->undefined_sig_members.insert({ checker.infer_key(*this), var });
            enclosing_module->signature_incomplete_module_abs->register_var(var);
            return var;
        }
    });

    this->var = outer_var;

    checker.exit_decl(this);
    return this->var;
}

const tir::Var* ModDecl::infer_head(TypeChecker& checker, LetRecBuilder& parent_builder) {
    build_body_there = &parent_builder;
    const CtorVar* ctor_var = nullptr;
    poly_params_infer_ptr = new std::unique_ptr<PolyParamsInfer>();
    auto& poly_params_infer = *poly_params_infer_ptr;
    if (poly_params) {
        poly_params_infer = checker.infer_poly_params(parent_builder, this->poly_params);

        build_body_there = &poly_params_infer->frames.back()->letrec;

        ctor_var = parent_builder.ctor_var(id, poly_params_infer->build_ctor_signature(0, is_sig ? NodeKind::Signature : NodeKind::Module));
        parent_builder.tie_var(ctor_var);
    }

    sig_var = build_body_there->sig_var(id);
    build_body_there->tie_var(sig_var);

    const Var* head;
    if (is_sig) {
        signature_incomplete_module_abs = new tir::AbstractBuilder(*build_body_there, "sig_mod_abs");
        signature_incomplete_module_letrec = new tir::LetRecBuilder(*signature_incomplete_module_abs, "sig_mod_letrec");

        // mod_var = signature_incomplete_module_letrec->mod_var(id, sig_var, false);
        // signature_incomplete_module_letrec->tie_var(mod_var);

        mod_var = build_body_there->mod_var(id, sig_var, false);
        build_body_there->tie_var(mod_var);
        infer_decls_in_this_builder = signature_incomplete_module_letrec;

        head = sig_var;
    } else {
        mod_var = build_body_there->mod_var(id, sig_var, false);
        build_body_there->tie_var(mod_var);
        infer_decls_in_this_builder = build_body_there;
        head = mod_var;
    }

    if (implements) {
        for (auto& signature : implements->signatures) {
            auto sig_var = signature->path.infer(checker, *infer_decls_in_this_builder, NodeKind::Signature)->as<SigVar>();
            if (!match_sig_var<SigError>(infer_decls_in_this_builder->scope, sig_var)) {
                implemented_signatures.push_back({signature->is_impl, sig_var});
            }
        }
    }

    if (poly_params) {
        head = ctor_var;
    }
    assert(head);
    return head;
}

const tir::Var* ExtTypeDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    if (!checker.enter_decl(this))
        return builder.type_error();
    const ExtType* ext_type = builder.unsafe().ext_type(loc, this);
    // Set the type before entering the args
    var = builder.type_var(id);
    builder.tie_var(var);
    std::vector<const Var*> args;
    for (auto& arg : args_) {
        if (auto t = std::get_if<Ptr<Type>>(&arg))
            args.emplace_back(checker.infer_type(builder, **t));
        else if (auto e = std::get_if<Ptr<Expr>>(&arg)) {
             if (!(*e)->is_constant())
                 checker.error((*e)->loc, "only constants are allowed as external type members");
             args.emplace_back(checker.infer_constant(builder, **e));
        } else
            assert(false);
    }
    ext_type->args = args;
    checker.exit_decl(this);
    builder.bind(var, ext_type);
    return var;
}

const tir::Var* ModDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    checker.enter_decl(this);

    if (!var)
        var = checker.infer_mod_head(*this);
    assert(var && this->infer_decls_in_this_builder);

    std::vector<const Var*> ctor_vars;
    std::unordered_map<const Key*, const tir::Var*> decls;
    std::unordered_map<const Key*, const tir::SigVar*> decl_sigs;
    for (auto& decl : this->decls) {
        if (auto use = decl->isa<UseDecl>(); use && use->is_alias())
            continue;
        auto var = checker.infer_mod_decl(*decl);
        if (auto named_decl = decl->isa<NamedDecl>()) {
            auto key = checker.infer_key(*named_decl);
            decls.emplace(key, var);
            decl_sigs.emplace(key, Sig::from_node(*infer_decls_in_this_builder, var));
            if (is_sig && undefined_sig_members.contains(key)) {
                // collect constructor variables, ordered by decl order
                ctor_vars.emplace_back(undefined_sig_members[key]);
            }
        }
    }

    if (is_sig) {
        std::unordered_set<const SigVar*> empty_impls;
        auto module_signature = infer_decls_in_this_builder->module_signature(loc, std::move(decls), std::move(empty_impls), this);
        // infer_decls_in_this_builder->bind(sig_var, module_signature);

        //ModExpr mod_expr = infer_decls_in_this_builder->finish_module(unbound_mod);
        SigExpr sig_expr = infer_decls_in_this_builder->finish_signature(module_signature);

        //auto incomplete_mod_ctor = infer_decls_in_this_builder->unsafe().mod_ctor(signature_incomplete_module_abs->scope, ctor_vars, mod_expr);
        auto sig_ctor = build_body_there->sig_ctor(loc, signature_incomplete_module_abs->scope, ctor_vars, sig_expr);

        //infer_decls_in_this_builder->bind(sig_var, )

        delete signature_incomplete_module_abs;
        delete signature_incomplete_module_letrec;

        // auto imported_sig = Sig::import_sig(*infer_decls_in_this_builder, incomplete_mod_ctor);
        // infer_decls_in_this_builder->bind(sig_var, imported_sig);
        build_body_there->bind(sig_var, build_body_there->incomplete_sig(loc, sig_ctor));
    } else {
        std::unordered_set<const SigVar*> implements_set;
        for (size_t i = 0; i < implemented_signatures.size(); i++) {
            auto [_, must_implement_sig] = implemented_signatures[i];
            UnifyState us(builder);
            check_mod_implements_sig(checker, *infer_decls_in_this_builder, loc, us, *this, decl_sigs, must_implement_sig, true);
            implements_set.emplace(must_implement_sig);
        }

        auto mod_sig = infer_decls_in_this_builder->module_signature(loc, false, std::move(decl_sigs), std::move(implements_set));
        infer_decls_in_this_builder->bind(sig_var, mod_sig);
        auto unbound_mod = infer_decls_in_this_builder->unsafe().module(loc, std::move(decls), mod_sig, this);
        infer_decls_in_this_builder->bind(mod_var, unbound_mod);
    }

    auto& poly_params_infer = *poly_params_infer_ptr;
    if (poly_params) {
        // auto type_params = checker.infer_poly_params(builder, &*this->poly_params);
        if (is_sig) {
            builder.bind(var, poly_params_infer->build_ctor(loc, sig_var));
        } else {
            builder.bind(var, poly_params_infer->build_ctor(loc, mod_var));
        }

        // delete poly_letrec;
        // delete poly_abs;
    }
    delete poly_params_infer_ptr;

    checker.exit_decl(this);
    return var;
}

const tir::Var* UseDecl::infer(TypeChecker& checker, LetRecBuilder& builder) {
    // Inserts a dummy definition
    // TODO: the way this currently works is hacky as heck.
    if (path.elems.back().is_wildcard()) {
        assert(false);
        // var = checker.mod_builder().add_in_module(checker.builder().unit_type(), checker.builder().decl_key(std::nullopt));
        // signature = var->signature();
        // return var;
    }

    if (is_alias()) {
        assert(false);
    }

    if (!checker.enter_decl(this))
        return builder.mod_error();

    if (auto inferred = path.infer_path(checker, builder, std::nullopt)) {
        // if the use isn't an alias, we're re-exporting the definitions which means we need to have fully inferred them!
        if (inferred->mod_decl)
            checker.infer_mod_decl(*inferred->mod_decl);
        var = inferred->var;
    }
    if (!var) {
        var = builder.mod_error();
    }

    checker.exit_decl(this);
    return var;
}

// Patterns ------------------------------------------------------------------------

const tir::Var* TypedPtrn::infer(TypeChecker& checker, LetRecBuilder& builder) {
    auto ptrn_type = checker.infer_type(builder, *type);
    return ptrn ? checker.check_ptrn(builder, *ptrn, ptrn_type) : ptrn_type;
}

const tir::Var* LiteralPtrn::infer(TypeChecker& checker, LetRecBuilder& builder) {
    auto type = checker.infer(builder, loc, lit)->type();
    if (is_float_type(type)) {
        checker.type_expected(loc, type, "integer, boolean, or string");
        return builder.type_error();
    }
    return type;
}

const tir::Var* LiteralPtrn::check(TypeChecker& checker, LetRecBuilder& builder, const artic::TypeVar* expected) {
    auto type = checker.check(builder, loc, lit, expected)->type();
    if (is_float_type(type)) {
        checker.type_expected(loc, type, "integer, boolean, or string");
        return builder.type_error();
    }
    return type;
}

const tir::Var* IdPtrn::infer(TypeChecker& checker, LetRecBuilder& builder) {
    return sub_ptrn
        ? checker.check_ptrn_decl(builder, *decl, checker.infer_ptrn(builder, *sub_ptrn))
        : checker.infer_ptrn_decl(builder, *decl);
}

const tir::Var* IdPtrn::check(TypeChecker& checker, LetRecBuilder& b, const artic::TypeVar* expected) {
    checker.check_ptrn_decl(b, *decl, decl->is_mut ? b.ref_type(expected, true, 0) : expected);
    if (sub_ptrn)
        checker.check_ptrn(b, *sub_ptrn, expected);
    return expected;
}

const tir::Var* FieldPtrn::check(TypeChecker& checker, LetRecBuilder& b, const artic::TypeVar* expected) {
    return checker.check_ptrn(b, *ptrn, expected);
}

const tir::Var* RecordPtrn::infer(TypeChecker& checker, LetRecBuilder& b) {
    auto path_type = path.infer_record_constructor(checker, b);
    if (!path_type)
        return b.error_value(b.type_error());

    //if (path_type->isa<TypeError>())
    auto [type_app, struct_type, _] = match_type_app_unapplied<artic::StructType>(b.scope, path_type);
    if (!struct_type ||
        (struct_type->decl->isa<StructDecl>() &&
         struct_type->decl->as<StructDecl>()->is_tuple_like)) {
        checker.type_expected(path.loc, path_type, "structure");
        return b.type_error();
    }

    auto check_fn = [&](ast::Ptrn& ptrn, const tir::TypeVar* type) { return checker.check_ptrn(b, ptrn, type); };
    checker.check_fields(loc, b, struct_type, path_type, fields, check_fn, "pattern");
    return checker.infer_record_type(b, path_type, type_app, struct_type, variant_index);
}

const tir::Var* CtorPtrn::infer(TypeChecker& checker, LetRecBuilder& b) {
    auto inferred_path = path.infer_path(checker, b, std::nullopt);
    if (inferred_path->option) {
        variant_index = inferred_path->option->index;
        auto [_, enum_type, body_s] = match_type_app_unapplied<EnumType>(b.scope, inferred_path->option->parent_type);
        if (enum_type) {
            if (arg)
                checker.check_ptrn(b, *arg, member_type(b, inferred_path->option->parent_type, inferred_path->option->index));
            return inferred_path->option->parent_type;
        }
        assert(false);
    }

    auto path_type = inferred_path->var->as<tir::TypeVar>();
    if (auto [type_app, struct_type, _] = match_type_app_unapplied<StructType>(b.scope, path_type); struct_type) {
        if (struct_type->is_tuple_like()) {
            auto decl = struct_type->decl->as<ast::StructDecl>();
            if (struct_type->member_count() == 0 && arg) {
                checker.error(loc, "constructor takes no argument");
                return b.type_error();
            }
            if (struct_type->member_count() > 0 && !arg) {
                checker.error(loc, "missing arguments to enumeration or structure constructor");
                return b.type_error();
            }
            if (arg) {
                auto ctor = decl->ctor_or_default_value(checker);
                if (auto ctor_var = ctor->isa<CtorVar>()) {
                    ctor = b.value_app(ctor_var, type_app->args);
                }
                assert(ctor->isa<ValueVar>());
                auto fn_t = match_type_var<tir::FnType>(b.scope, ctor->as<ValueVar>()->type());
                auto dom = fn_t->dom;
                checker.check_ptrn(b, *arg, dom);
            }
            return path_type;
        }
    }
    checker.type_expected(path.loc, path_type, "enumeration or structure");
    return b.type_error();

    /*if (!path.decl->isa<CtorDecl>()) {
        checker.error(path.loc, "structure or enumeration constructor expected");
        return checker.builder().type_error();
    }
    if (auto struct_type = match_app<artic::StructType>(path_type).second;
        (struct_type && struct_type->is_tuple_like() && struct_type->member_count() == 0) ||
        match_app<artic::EnumType>(path_type).second) {
        variant_index = path.elems.back().index; // Only used for enumeration constructors
        if (arg) {
            checker.error(loc, "constructor takes no argument");
            return checker.builder().type_error();
        }
        return path_type;
    } else if (auto fn_type = path_type->isa<artic::FnType>()) {
        if (!arg) {
            checker.error(loc, "missing arguments to enumeration or structure constructor");
            return checker.builder().type_error();
        }
        checker.check(*arg, fn_type->dom);
        if (match_app<artic::EnumType>(fn_type->codom).second)
            variant_index = path.elems.back().index;
        return fn_type->codom;
    } else
        return checker.type_expected(path.loc, path_type, "enumeration or structure");*/
}

const tir::Var* TuplePtrn::infer(TypeChecker& checker, LetRecBuilder& b) {
    SmallArray<const artic::TypeVar*> arg_types(args.size());
    for (size_t i = 0, n = args.size(); i < n; ++i)
        arg_types[i] = checker.infer_ptrn(b, *args[i]);
    return b.tuple_type(arg_types);
}

const tir::Var* TuplePtrn::check(TypeChecker& checker, LetRecBuilder& b, const artic::TypeVar* expected) {
    if (auto tuple_type = match_type_var<tir::TupleType>(b.scope, expected)) {
        if (args.size() != tuple_type->args.size()) {
            checker.bad_arguments(loc, "tuple pattern", args.size(), tuple_type->args.size());
            return b.error_value(expected);
        }
        for (size_t i = 0, n = args.size(); i < n; ++i)
            checker.check_ptrn(b, *args[i], member_type(b, expected, i));
        return expected;
    }
    checker.incompatible_type(loc, "tuple pattern", expected);
    return expected;
}

const tir::Var* ArrayPtrn::infer(TypeChecker& checker, LetRecBuilder& b) {
    return checker.infer_array(b, loc, "array pattern", elems.size(), is_simd, [&] {
        auto elem_type = checker.infer_ptrn(b, *elems.front());
        for (size_t i = 1, n = elems.size(); i < n; ++i) {
            checker.check_ptrn(b, *elems[i], elem_type);
        }
        return elem_type;
    });
}

const tir::Var* ArrayPtrn::check(TypeChecker& checker, LetRecBuilder& builder, const artic::TypeVar* expected) {
    return checker.check_array(builder, loc, "array pattern",
        expected, elems.size(), is_simd, [&] (auto elem_type) {
        for (auto& elem : elems)
            checker.check_ptrn(builder, *elem, elem_type);
    });
}

} // namespace ast

} // namespace artic
