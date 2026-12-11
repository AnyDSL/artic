#include "artic/tir/builder.h"

#include "artic/tir/rewrite.h"
#include "artic/tir/scope.h"
#include "artic/tir/inspect.h"

namespace artic::tir {

Arena::Arena() {}

Arena::~Arena() {
    for (auto t : types_)
        delete t;
}

const PrimType* Builder::Unsafe::prim_type(ast::PrimType::Tag tag) {
    return arena.insert<PrimType>(arena, tag);
}

const TypeVar* Builder::prim_type(ast::PrimType::Tag tag) {
    return schedule_type(unsafe().prim_type(tag));
}

const PrimType* Builder::Unsafe::bool_type() {
    return prim_type(ast::PrimType::Bool);
}

const TypeVar* Builder::bool_type() {
    return schedule_type(unsafe().bool_type());
}

const BottomType* Builder::Unsafe::bottom_type() {
    return arena.insert<BottomType>(arena);
}

const TypeVar* Builder::bottom_type() {
    return schedule_type(unsafe().bottom_type());
}

const TopType* Builder::Unsafe::top_type() {
    return arena.insert<TopType>(arena);
}

const TypeVar* Builder::top_type() {
    return schedule_type(unsafe().top_type());
}

const NoRetType* Builder::Unsafe::no_ret_type() {
    return arena.insert<NoRetType>(arena);
}

const TypeVar* Builder::no_ret_type() {
    return schedule_type(unsafe().no_ret_type());
}

const TypeError* Builder::Unsafe::type_error() {
    return arena.insert<TypeError>(arena);
}

const TypeVar* Builder::type_error() {
    return schedule_type(unsafe().type_error());
}

const TupleType* Builder::Unsafe::unit_type() {
    return tuple_type({});
}

const TypeVar* Builder::unit_type() {
    return tuple_type({});
}

const TupleType* Builder::Unsafe::tuple_type(const ArrayRef<const TypeVar*>& elems) {
    return arena.insert<TupleType>(arena, std::move(elems));
}

const TypeVar* Builder::tuple_type(const ArrayRef<const TypeVar*>& elems) {
    return schedule_type(unsafe().tuple_type(elems));
}

const SizedArrayType* Builder::Unsafe::sized_array_type(const TypeVar* elem, size_t size, bool is_simd) {
    return arena.insert<SizedArrayType>(arena, elem, size, is_simd);
}

const TypeVar* Builder::sized_array_type(const TypeVar* elem, size_t size, bool is_simd) {
    return schedule_type(unsafe().sized_array_type(elem, size, is_simd));
}

const UnsizedArrayType* Builder::Unsafe::unsized_array_type(const TypeVar* elem) {
    return arena.insert<UnsizedArrayType>(arena, elem);
}

const TypeVar* Builder::unsized_array_type(const TypeVar* elem) {
    return schedule_type(unsafe().unsized_array_type(elem));
}

const PtrType* Builder::Unsafe::ptr_type(const TypeVar* pointee, bool is_mut, size_t addr_space) {
    return arena.insert<PtrType>(arena, pointee, is_mut, addr_space);
}

const TypeVar* Builder::ptr_type(const TypeVar* pointee, bool is_mut, size_t addr_space) {
    return schedule_type(unsafe().ptr_type(pointee, is_mut, addr_space));
}

const RefType* Builder::Unsafe::ref_type(const TypeVar* pointee, bool is_mut, size_t addr_space) {
    return arena.insert<RefType>(arena, pointee, is_mut, addr_space);
}

const TypeVar* Builder::ref_type(const TypeVar* pointee, bool is_mut, size_t addr_space) {
    return schedule_type(unsafe().ref_type(pointee, is_mut, addr_space));
}

const FnType* Builder::Unsafe::fn_type(const TypeVar* dom, const TypeVar* codom) {
    return arena.insert<FnType>(arena, dom, codom);
}

const TypeVar* Builder::fn_type(const TypeVar* dom, const TypeVar* codom) {
    return schedule_type(unsafe().fn_type(dom, codom));
}

const FnType* Builder::Unsafe::cn_type(const TypeVar* dom) {
    return fn_type(dom, builder.enclosing_let_rec().no_ret_type());
}

const TypeVar* Builder::cn_type(const TypeVar* dom) {
    return schedule_type(unsafe().cn_type(dom));
}

/*const TypeVar* Builder::type_var(const ast::TypeParam* param) {
    return arena.insert<TypeVar>(arena, param);
}

const ForallType* Builder::forall_type(ArrayRef<const TypeVar*> type_params, const ast::FnDecl& decl) {
    return arena.insert<ForallType>(arena, type_params, decl);
}

const ForallType* Builder::forall_type(ArrayRef<const TypeVar*> type_params, const ast::ImplicitDecl& decl) {
    return arena.insert<ForallType>(arena, type_params, decl);
}*/

const StructType* Builder::Unsafe::struct_type(NominalLoc loc, const ast::RecordDecl* decl) {
    return builder.arena.insert<StructType>(builder.arena, loc, decl);
}

const EnumType* Builder::Unsafe::enum_type(NominalLoc loc, const ast::EnumDecl* decl) {
    return builder.arena.insert<EnumType>(builder.arena, loc, decl);
}


const ExtType* Builder::Unsafe::ext_type(NominalLoc loc, const ast::ExtTypeDecl* decl) {
    return builder.arena.insert<ExtType>(builder, loc, decl);
}

const TypeVar* Builder::type_var(std::optional<ast::Identifier> id) {
    return arena.insert<TypeVar>(arena, id);
}

const TypeApp* Builder::Unsafe::type_app(const CtorVar* applied, const ArrayRef<const Var*>& type_args) {
    return builder.arena.insert<TypeApp>(builder, applied, std::move(type_args));
}

const TypeVar* Builder::type_app(const CtorVar* applied, const ArrayRef<const Var*>& type_args) {
    return schedule_type(unsafe().type_app(applied, type_args));
}

const Key* Builder::Unsafe::decl_key(const std::string& name) {
    return builder.arena.insert<Key>(builder.arena, name);
}

const ConstructorConstructor* Builder::Unsafe::ctor_ctor(NominalLoc loc, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, CtorExpr expr) {
    return builder.arena.insert<ConstructorConstructor>(builder, loc, scope, transparent, params, expr);
}

const CtorVar* Builder::ctor_ctor(NominalLoc loc, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, CtorExpr expr) {
    return schedule_ctor(unsafe().ctor_ctor(loc, scope, transparent, params, expr));
}

const LetRecCtor* Builder::Unsafe::ctor_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>& contents, CtorExpr expr) {
    return builder.arena.insert<LetRecCtor>(builder, builder.scope, contents, expr);
}

CtorExpr LetRecBuilder::finish_ctor(CtorExpr expr) {
    assert(!finished);
    if (!contents.empty())
        expr = unsafe().ctor_let_rec(expand_contents(), expr);
    finished = true;
    return expr;
}

const ModVar* Builder::mod_var(std::optional<ast::Identifier> id, const SigVar* sig, bool is_impl_param) {
    return arena.insert<ModVar>(*this, id, sig, is_impl_param);
}

const ModError* Builder::Unsafe::mod_error() {
    return arena.insert<ModError>(builder);
}

const ModVar* Builder::mod_error() {
    return schedule_mod(unsafe().mod_error());
}

const Module* Builder::Unsafe::module(NominalLoc loc, std::unordered_map<const Key*, const Var*>&& decls, const SigVar* sig, const ast::ModDecl* decl) {
    return builder.arena.insert<Module>(builder, loc, std::move(decls), sig, decl);
}

const SigVar* Builder::module_signature(NominalLoc loc, std::unordered_map<const Key*, const Var*>&& decls, std::unordered_set<const SigVar*>&& implements, const ast::ModDecl* decl) {
    std::unordered_map<const Key*, const SigVar*> sig_elems;
    for (auto [key, val] : decls) {
        sig_elems[key] = Sig::from_node(*this, val);
    }
    return module_signature(loc, true, std::move(sig_elems), std::move(implements));
}

const Mod* Builder::Unsafe::mod_mod_access(const ModVar* src, const Key* key) {
    if (auto mod = match_mod_var<Module>(builder.scope, src)) {
        if (auto found = mod->lookup(key))
            return artic::as_dyn<const ModVar*>(found);
    }
    return arena.insert<ModModAccess>(builder, src, key);
}

const ModVar* Builder::mod_mod_access(const ModVar* src, const Key* key) {
    return maybe_schedule_mod(unsafe().mod_mod_access(src, key));
}

const ModTypeAccess* Builder::Unsafe::mod_type_access(const ModVar* src, const Key* key) {
    return builder.arena.insert<ModTypeAccess>(builder, src, key);
}

const TypeVar* Builder::mod_type_access(const ModVar* src, const Key* key) {
    if (auto mod = match_mod_var<Module>(scope, src)) {
        if (auto found = mod->lookup(key))
            return artic::as_dyn<const TypeVar*>(found);
    }
    auto [member, member_s] = lookup_module_member(scope, src->signature(), key);
    assert(member);
    if (auto sig_type = match_sig_var<TypeSignature>(scope, member)) {
        if (sig_type->type) {
            assert(scope.is_in_scope(sig_type->type));
            return sig_type->type;
        }
    }
    return maybe_schedule_type(unsafe().mod_type_access(src, key));
}

const Value* Builder::Unsafe::mod_value_access(const ModVar* src, const Key* key) {
    if (auto mod = match_mod_var<Module>(builder.scope, src)) {
        if (auto found = mod->lookup(key))
            return artic::as_dyn<const ValueVar*>(found);
    }
    return builder.arena.insert<ModValueAccess>(builder, src, key);
}

const ValueVar* Builder::mod_value_access(const ModVar* src, const Key* key) {
    return maybe_schedule_value(unsafe().mod_value_access(src, key));
}

const ValueApp* Builder::Unsafe::value_app(const CtorVar* applied, const ArrayRef<const Var*>& type_args) {
    return builder.arena.insert<ValueApp>(builder, applied, std::move(type_args));
}

const ValueVar* Builder::value_app(const CtorVar* applied, const ArrayRef<const Var*>& type_args) {
    return schedule_value(unsafe().value_app(applied, type_args));
}

const Var* Builder::mod_access(const ModVar* src, const Key* key) {
    auto [member, member_s] = lookup_module_member(scope, src->signature(), key);
    assert(member);
    if (match_sig_var<ModSignature>(member_s, member)) {
        return mod_mod_access(src, key);
    } else if (match_sig_var<TypeSignature>(member_s, member)) {
        return mod_type_access(src, key);
    } else if (match_sig_var<ValueSignature>(member_s, member)) {
        return mod_value_access(src, key);
    }
    assert(false);
    return nullptr;
}

const ModCtor* Builder::Unsafe::mod_ctor(NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, ModExpr body) {
    return builder.arena.insert<ModCtor>(builder, loc, scope, params, body);
}

const CtorVar* Builder::mod_ctor(NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, ModExpr body) {
    return schedule_ctor(unsafe().mod_ctor(loc, scope, params, body));
}

const TypeCtor* Builder::Unsafe::type_ctor(NominalLoc loc, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, TypeExpr body) {
    return builder.arena.insert<TypeCtor>(builder, loc, scope, transparent, params, body);
}

const CtorVar* Builder::type_ctor(NominalLoc loc, Scope& scope, bool transparent, const ArrayRef<const Var*>& params, TypeExpr body) {
    return schedule_ctor(unsafe().type_ctor(loc, scope, transparent, params, body));
}

const ValueCtor* Builder::Unsafe::value_ctor(NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, ValueExpr body) {
    return builder.arena.insert<ValueCtor>(builder, loc, scope, params, body);
}

const CtorVar* Builder::value_ctor(NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, ValueExpr body) {
    return schedule_ctor(unsafe().value_ctor(loc, scope, params, body));
}

const CtorVar* Builder::ctor_var(std::optional<ast::Identifier> id, const SigVar* sig) {
    auto var = arena.insert<CtorVar>(arena, id, sig);
    return var;
}

const SigVar* Builder::sig_var(std::optional<ast::Identifier> id) {
    return arena.insert<SigVar>(*this, id);
}

const SigError* Builder::Unsafe::sig_error() {
    return arena.insert<SigError>(arena);
}

const SigVar* Builder::sig_error() {
    return schedule_sig(unsafe().sig_error());
}

const ModApp* Builder::Unsafe::mod_app(const CtorVar* applicand, const ArrayRef<const Var*>& args) {
    return builder.arena.insert<ModApp>(builder, applicand, args);
}

const ModVar* Builder::mod_app(const CtorVar* applicand, const ArrayRef<const Var*>& args) {
    return schedule(unsafe().mod_app(applicand, args))->as<ModVar>();
}

const ErrorValue* Builder::Unsafe::error_value(const TypeVar* t) {
    return arena.insert<ErrorValue>(arena, t);
}

const ValueVar* Builder::error_value(const TypeVar* t) {
    return schedule_value(unsafe().error_value(t));
}

const ErrorValue* Builder::Unsafe::error_value() {
    return error_value(builder.enclosing_let_rec().type_error());
}

const ValueVar* Builder::error_value() {
    return schedule_value(unsafe().error_value());
}

const GlobalVariable* Builder::Unsafe::global_variable(NominalLoc loc, const TypeVar* value_type, bool is_mut, std::optional<ValueExpr>&& init, const ast::StaticDecl* decl) {
    return arena.insert<GlobalVariable>(builder, loc, value_type, is_mut, std::move(init), decl);
}

const TypedLiteral* Builder::Unsafe::typed_literal(Literal literal, const TypeVar* type) {
    // TODO: normalize literal representation based on type
    return arena.insert<TypedLiteral>(builder, literal, type);
}

const ValueVar* Builder::typed_literal(Literal literal, const TypeVar* type) {
    return schedule_value(unsafe().typed_literal(literal, type));
}

const Undef* Builder::Unsafe::undef(const TypeVar* type) {
    return arena.insert<Undef>(arena, type);
}

const ValueVar* Builder::undef(const TypeVar* type) {
    return schedule_value(unsafe().undef(type));
}

const Function* Builder::Unsafe::function(NominalLoc loc, const ValueVar* param, Scope& scope, const TypeVar* codom, const ast::FnDecl* decl) {
    return builder.arena.insert<Function>(builder, loc, scope, param, codom, decl);
}

const Value* Builder::Unsafe::builtin(NominalLoc loc, Builtin::Tag tag, const ArrayRef<const Var*>& args) {
    return builder.arena.insert<Builtin>(builder, loc, tag, args);
}

const Value* Builder::Unsafe::memop(NominalLoc loc, MemOp::Tag tag, const ValueVar* ptr, const ArrayRef<const ValueVar*>& ops) {
    return builder.arena.insert<MemOp>(builder, loc, tag, ptr, ops);
}

const ValueVar* ExprBuilder::memop(NominalLoc loc, MemOp::Tag tag, const ValueVar* ptr, const ArrayRef<const ValueVar*>& ops) {
    return bind_value(unsafe().memop(loc, tag, ptr, ops));
}

const ValueVar* ExprBuilder::builtin(NominalLoc loc, Builtin::Tag tag, const ArrayRef<const Var*>& args) {
    return bind_value(unsafe().builtin(loc, tag, args));
}

const Value* Builder::Unsafe::mathop(NominalLoc loc, thorin::MathOpTag tag, const ArrayRef<const ValueVar*>& args) {
    return builder.arena.insert<MathOp>(builder, loc, tag, args);
}

const ValueVar* ExprBuilder::mathop(NominalLoc loc, thorin::MathOpTag tag, const ArrayRef<const ValueVar*>& args) {
    return bind_value(unsafe().mathop(loc, tag, args));
}

const Asm* Builder::Unsafe::ass(NominalLoc loc, std::string src, const ArrayRef<Asm::Constr>& ins, const ArrayRef<Asm::Constr>& outs, const ArrayRef<std::string>& clobs, const ArrayRef<std::string>& opts) {
    return arena.insert<Asm>(builder, loc, src, ins, outs, clobs, opts);
}

const ValueVar* ExprBuilder::ass(NominalLoc loc, std::string src, const ArrayRef<Asm::Constr>& ins, const ArrayRef<Asm::Constr>& outs, const ArrayRef<std::string>& clobs, const ArrayRef<std::string>& opts) {
    return bind_value(unsafe().ass(loc, src, ins, outs, clobs, opts));
}

const Unit* Builder::Unsafe::unit() {
    return arena.insert<Unit>(arena, builder.enclosing_let_rec().unit_type());
}

const ValueVar* Builder::unit() {
    return schedule_value(unsafe().unit());
}

const ValueVar* Builder::value_var(std::optional<ast::Identifier> id, const TypeVar* type) {
    return arena.insert<ValueVar>(arena, id, type);
}

const LocalVariable* Builder::Unsafe::local_variable(NominalLoc loc, const TypeVar* value_type) {
    return builder.arena.insert<LocalVariable>(builder, loc, value_type);
}

const ValueVar* ExprBuilder::local_variable(NominalLoc loc, const TypeVar* value_type) {
    return bind_value(unsafe().local_variable(loc, value_type));
}

const Value* Builder::Unsafe::implicit_cast(NominalLoc loc, const ValueVar* src, const TypeVar* dst) {
    return builder.arena.insert<ImplicitCast>(builder, loc, src, dst);
}

const ValueVar* ExprBuilder::implicit_cast(NominalLoc loc, const ValueVar* src, const TypeVar* dst) {
    return bind_value(unsafe().implicit_cast(loc, src, dst));
}

const Value* Builder::Unsafe::cast(NominalLoc loc, const ValueVar* src, const TypeVar* dst) {
    return builder.arena.insert<tir::Cast>(builder.arena, loc, src, dst);
}

const ValueVar* ExprBuilder::cast(NominalLoc loc, const ValueVar* src, const TypeVar* dst) {
    return bind_value(unsafe().cast(loc, src, dst));
}

const Value* Builder::Unsafe::call(NominalLoc loc, const ValueVar* callee, const ValueVar* arg) {
    return builder.arena.insert<Call>(builder, loc, callee, arg);
}

const ValueVar* ExprBuilder::call(NominalLoc loc, const ValueVar* callee, const ValueVar* arg) {
    return bind_value(unsafe().call(loc, callee, arg));
}

const Agg* Builder::Unsafe::agg(NominalLoc loc, const TypeVar* type, const ArrayRef<const ValueVar*>& args) {
    return builder.arena.insert<Agg>(builder, loc, type, args);
}

const ValueVar* Builder::agg(NominalLoc loc, const TypeVar* type, const ArrayRef<const ValueVar*>& args) {
    return schedule_value(unsafe().agg(loc, type, args));
}

const Repeat* Builder::Unsafe::repeat(NominalLoc loc, const TypeVar* type, const ValueVar* elem) {
    return builder.arena.insert<Repeat>(builder, loc, type, elem);
}

const ValueVar* Builder::repeat(NominalLoc loc, const TypeVar* type, const ValueVar* elem) {
    return schedule_value(unsafe().repeat(loc, type, elem));
}

inline static const TypeVar* tuple_type_from_elems(Builder& builder, const ArrayRef<const ValueVar*>& args) {
    Array<const TypeVar*> types(args.size());
    for (size_t i = 0; i < args.size(); i++) {
        types[i] = args[i]->type();
    }
    return builder.enclosing_let_rec().tuple_type(types);
}

const Agg* Builder::Unsafe::tuple(NominalLoc loc, const ArrayRef<const ValueVar*>& args) {
    return agg(loc, tuple_type_from_elems(builder, args), args);
}

const ValueVar* Builder::tuple(NominalLoc loc, const ArrayRef<const ValueVar*>& args) {
    return schedule_value(unsafe().tuple(loc, args));
}

const Value* Builder::Unsafe::extract(NominalLoc loc, const ValueVar* src, const ValueVar* idx) {
    return builder.arena.insert<Extract>(builder, loc, src, idx);
}

const ValueVar* ExprBuilder::extract(NominalLoc loc, const ValueVar* src, const ValueVar* idx) {
    return bind_value(unsafe().extract(loc, src, idx));
}

const Value* Builder::Unsafe::proj(NominalLoc loc, const ValueVar* src, const ValueVar* idx) {
    return builder.arena.insert<Proj>(builder, loc, src, idx);
}

const ValueVar* ExprBuilder::proj(NominalLoc loc, const ValueVar* src, const ValueVar* idx) {
    return bind_value(unsafe().proj(loc, src, idx));
}

const Value* Builder::Unsafe::insert(NominalLoc loc, const ValueVar* src, const ValueVar* idx, const ValueVar* elem) {
    return builder.arena.insert<Insert>(builder, loc, src, idx, elem);
}

const ValueVar* ExprBuilder::insert(NominalLoc loc, const ValueVar* src, const ValueVar* idx, const ValueVar* elem) {
    return bind_value(unsafe().insert(loc, src, idx, elem));
}

const Variant* Builder::Unsafe::variant(NominalLoc loc, const TypeVar* type, size_t idx, const ValueVar* elem) {
    return builder.arena.insert<Variant>(builder, loc, type, idx, elem);
}

const ValueVar* Builder::variant(NominalLoc loc, const TypeVar* type, size_t idx, const ValueVar* elem) {
    return schedule_value(unsafe().variant(loc, type, idx, elem));
}

const Value* Builder::Unsafe::variant_index(NominalLoc loc, const ValueVar* value) {
    return builder.arena.insert<VariantIndex>(builder, loc, value);
}

const ValueVar* ExprBuilder::variant_index(NominalLoc loc, const ValueVar* value) {
    return bind_value(unsafe().variant_index(loc, value));
}

const Value* Builder::Unsafe::variant_extract(NominalLoc loc, const ValueVar* value, size_t idx) {
    return builder.arena.insert<VariantExtract>(builder, loc, value, idx);
}

const ValueVar* ExprBuilder::variant_extract(NominalLoc loc, const ValueVar* value, size_t idx) {
    return bind_value(unsafe().variant_extract(loc, value, idx));
}

const Value* Builder::Unsafe::unop(NominalLoc loc, ast::UnaryExpr::Tag tag, const ValueVar* arg) {
    return builder.arena.insert<UnOp>(builder, loc, tag, arg);
}

const ValueVar* ExprBuilder::unop(NominalLoc loc, ast::UnaryExpr::Tag tag, const ValueVar* arg) {
    return bind_value(unsafe().unop(loc, tag, arg));
}

const Value* Builder::Unsafe::binop(NominalLoc loc, ast::BinaryExpr::Tag tag, const ValueVar* lhs, const ValueVar* rhs) {
    return builder.arena.insert<BinOp>(builder, loc, tag, lhs, rhs);
}

const ValueVar* ExprBuilder::binop(NominalLoc loc, ast::BinaryExpr::Tag tag, const ValueVar* lhs, const ValueVar* rhs) {
    return bind_value(unsafe().binop(loc, tag, lhs, rhs));
}

const Block* Builder::Unsafe::block(NominalLoc loc, ValueExpr expr) {
    return builder.arena.insert<Block>(builder, loc, expr);
}

const Branch* Builder::Unsafe::branch(NominalLoc loc, const ValueVar* cond, const Function* true_branch, const Function* else_branch) {
    return builder.arena.insert<Branch>(builder, loc, cond, true_branch, else_branch);
}

const Match::Ptrn* Builder::Unsafe::trivial_match_ptrn(const TypeVar* type) {
    return builder.arena.insert<Match::Ptrn>(builder.arena, type);
}

const Match::Ptrn* Builder::Unsafe::variant_match_ptrn(const TypeVar* type, size_t index, const Match::Ptrn* sub_ptrn) {
    return builder.arena.insert<Match::Ptrn>(builder.arena, type, index, sub_ptrn);
}

const Match::Ptrn* Builder::Unsafe::compound_match_ptrn(const TypeVar* type, const ArrayRef<std::tuple<size_t, const Match::Ptrn*>>& elems, const Match::Ptrn* sub_ptrn) {
    return builder.arena.insert<Match::Ptrn>(builder.arena, type, elems, sub_ptrn);
}

const Match::Ptrn* Builder::Unsafe::literal_match_ptrn(const TypeVar* type, Literal literal, const Match::Ptrn* sub_ptrn) {
    return builder.arena.insert<Match::Ptrn>(builder.arena, type, literal, sub_ptrn);
}

const Match* Builder::Unsafe::match(NominalLoc loc, const ValueVar* value, Array<Match::Case>&& cases) {
    return builder.arena.insert<Match>(builder, loc, value, std::move(cases));
}

const Switch* Builder::Unsafe::switch_(NominalLoc loc, const ValueVar* value, const Function* default_case, Array<Switch::Case>&& cases) {
    return builder.arena.insert<Switch>(builder, loc, value, default_case, std::move(cases));
}

ValueExpr ExprBuilder::finish_match(NominalLoc tail_loc, const ValueVar* value, Array<Match::Case>&& cases) {
    return finish(expr_loc, bind_value(unsafe().match(tail_loc, value, std::move(cases))));
}

ValueExpr ExprBuilder::finish_branch(NominalLoc tail_loc, const ValueVar* cond, const Function* true_branch, const Function* else_branch) {
    return finish(expr_loc, bind_value(unsafe().branch(tail_loc, cond, true_branch, else_branch)));
}

ValueExpr ExprBuilder::finish_tailcall(NominalLoc tail_loc, const ValueVar* callee, const ValueVar* arg) {
    return finish(expr_loc, bind_value(unsafe().call(tail_loc, callee, arg)));
}

const Control* Builder::Unsafe::control(NominalLoc loc, const Function* fn) {
    return builder.arena.insert<Control>(builder, loc, fn);
}

const ValueVar* ExprBuilder::control(NominalLoc loc, const Function* fn) {
    return bind_value(unsafe().control(loc, fn));
}

const ValueVar* ExprBuilder::block(NominalLoc loc, ValueExpr expr) {
    return bind_value(unsafe().block(loc, expr));
}

bool ExprBuilder::may_bind(NodeKind kind) {
    return kind == NodeKind::Value;
}

void ExprBuilder::bind(const Var* var, const Node* node) {
    auto value_var = var->as<ValueVar>();
    auto value = artic::as_dyn<const Value*>(node);
    add_binding(value_var, value);
}

void ExprBuilder::add_binding(const ValueVar* var, const Value* value) {
    seq.emplace_back(Seq::Bind(var, value));
    scope.insert(var, value);
}

const ValueVar* ExprBuilder::bind_value(const Value* value) {
    if (auto var = artic::isa<const ValueVar*>(value))
        return var;
    auto def = artic::isa<const ValueDef*>(value);
    assert(!def->bound_to);
    //if (def->bound_to)
    //    return def->bound_to->as<ValueVar>();
    auto param = this->value_var(std::nullopt, value->type());
    bind(param, def);
    return param;
}

ExprBuilder::ExprBuilder(Builder& parent, NominalLoc expr_loc, std::string name)
    : Builder(parent.arena, parent.scope.new_child(name), &parent), expr_loc(expr_loc)
{}

// void ExprBuilder::bind(const ValueVar* param, const Value* value) {
//     if (value->type()->isa<TypeError>())
//         value = enclosing_let_rec().error_value(param->type());
//     add_instruction(unsafe().bind(param, value));
// }

ValueExpr ExprBuilder::finish(NominalLoc loc, ValueExpr expr) {
    assert(!finished);
    finished = true;
    // std::vector<const ValueDef*> filtered_values;
    // for (size_t i = 0; i < seq.size(); i++) {
    //     auto value = seq[i]->isa<ValueDef>();
    //     // get rid of non-computations
    //     if (!value || !value->is_computation())
    //         continue;
    //     filtered_values.push_back(value);
    // }
    // if (filtered_values.empty())
    //     return last;
    if (seq.empty())
        return expr;
    return arena.insert<Seq>(*this, loc, seq, expr);
}

/*const Value* ExprBuilder::finish_unit() {
    return finish(enclosing_let_rec().unit());
}*/

const ModSignature* Builder::Unsafe::module_signature(NominalLoc loc, bool nominal, std::unordered_map<const Key*, const SigVar*>&& elems, std::unordered_set<const SigVar*>&& implements) {
    return builder.arena.insert<ModSignature>(builder, loc, nominal, std::move(elems), std::move(implements));
}

const SigVar* Builder::module_signature(NominalLoc loc, bool nominal, std::unordered_map<const Key*, const SigVar*>&& elems, std::unordered_set<const SigVar*>&& implements) {
    return schedule_sig(unsafe().module_signature(loc, nominal, std::move(elems), std::move(implements)));
}

const ValueSignature* Builder::Unsafe::value_signature(const TypeVar* inner) {
    return builder.arena.insert<ValueSignature>(builder, inner);
}

const SigVar* Builder::value_signature(const TypeVar* inner) {
    return schedule_sig(unsafe().value_signature(inner));
}

const TypeSignature* Builder::Unsafe::type_signature(const TypeVar* inner) {
    return builder.arena.insert<TypeSignature>(builder, inner);
}

const SigVar* Builder::type_signature(const TypeVar* inner) {
    return schedule_sig(unsafe().type_signature(inner));
}

const CtorSignature* Builder::Unsafe::ctor_signature(const ArrayRef<NodeKind>& dom, std::variant<const SigVar*, NodeKind> codom) {
    return builder.arena.insert<CtorSignature>(builder, dom, codom);
}

const SigVar* Builder::ctor_signature(const ArrayRef<NodeKind>& dom, std::variant<const SigVar*, NodeKind> codom) {
    return schedule_sig(unsafe().ctor_signature(dom, codom));
}

const SignatureConstructor* Builder::Unsafe::sig_ctor(NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, SigExpr expr) {
    return builder.arena.insert<SignatureConstructor>(builder, loc, scope, params, expr);
}

const CtorVar* Builder::sig_ctor(NominalLoc loc, Scope& scope, const ArrayRef<const Var*>& params, SigExpr expr) {
    return schedule_ctor(unsafe().sig_ctor(loc, scope, params, expr));
}

const IncompleteSignature* Builder::Unsafe::incomplete_sig(NominalLoc loc, const CtorVar* var) {
    return builder.arena.insert<IncompleteSignature>(builder, loc, var);
}

const SigVar* Builder::incomplete_sig(NominalLoc loc, const CtorVar* var) {
    return schedule_sig(unsafe().incomplete_sig(loc, var));
}

const SigApp* Builder::Unsafe::sig_app(const CtorVar* applicand, const ArrayRef<const Var*>& args) {
    return builder.arena.insert<SigApp>(builder, applicand, args);
}

const SigVar* Builder::sig_app(const CtorVar* applicand, const ArrayRef<const Var*>& args) {
    return schedule_sig(unsafe().sig_app(applicand, args));
}

void Builder::reparent(Builder& new_parent) {
    // assert(parent->scope.is_child_of(&new_parent.scope));
    scope.reparent(&new_parent.scope);
    parent = &new_parent;
}

LetRecBuilder& Builder::enclosing_let_rec() {
    for (Builder* b = this; b; b = b->parent) {
        if (auto mb = b->isa<LetRecBuilder>()) {
            return *mb;
        }
    }
    assert(false);
}

ExprBuilder& Builder::enclosing_expr() {
    for (Builder* b = this; b; b = b->parent) {
        if (auto mb = b->isa<ExprBuilder>()) {
            return *mb;
        }
    }
    assert(false);
}

LetRecBuilder::LetRecBuilder(Builder& parent, std::string name) : Builder(parent.arena, parent.scope.new_child(name), &parent) {}
LetRecBuilder::LetRecBuilder(Root& root) : Builder(*root.arena, root.scope, nullptr) {}

LetRecBuilder::~LetRecBuilder() {}

static inline std::vector<const Scope*> get_suffix(const Scope* base, const Scope* inner) {
    std::vector<const Scope*> lpath;
    for (const Scope* l = base; l; l = l->parent) {
        lpath.emplace(lpath.begin(), l);
    }
    std::vector<const Scope*> rpath;
    for (const Scope* r = inner; r; r = r->parent) {
        rpath.emplace(rpath.begin(), r);
    }
    assert(rpath.size() >= lpath.size());
    size_t i = 0;
    for (; i < lpath.size() && i < rpath.size(); i++) {
        if (lpath[i] != rpath[i])
            break;
    }
    std::vector<const Scope*> suffix;
    for (; i < rpath.size(); i++) {
        suffix.emplace_back(rpath[i]);
    }
    return suffix;
}

/*struct Importer : public Rewriter {
    ModuleBuilder& builder;
    std::vector<const Scope*> suffix;

    Importer(ModuleBuilder& builder, const Scope& inner)
        : Rewriter(builder.arena, builder.arena), builder(builder) {
        suffix = get_suffix(&builder.scope, &inner);
        builder_ = &builder;
    }

    const ModVar* import_mod_var(const ModVar* old) {
        auto search_key = old->key;
        const ModValue* import_from = nullptr;

        // re-enter modules to find the damn thing
        for (size_t i = 0; i < suffix.size(); i++) {
            if (!suffix[i]->owner || !suffix[i]->owner->isa<Module>()) {
                assert(false && "we're importing something that is not reachable through modules");
                break;
            }
            auto mod = suffix[i]->owner->as<Module>();
            assert(mod->var);
            if (!import_from) {
                import_from = mod->var;
            } else {
                auto next_key = mod->var->key;
                import_from = builder.mod_access(import_from, next_key, import_from->signature()->mod_signature[next_key]);
            }

            assert(import_from->is_simple());

            auto sig = import_from->signature();
            assert(sig->elem_kind == NodeKind::Module);

            if (sig->mod_signature.contains(search_key)) {
                return builder.mod_access(import_from, search_key, sig->mod_signature[search_key]);
            }
        }

        assert(false);
    }

    const Node* rewrite(const Node* old, bool immediate) override {
        // if (immediate) {
        //     return old->rewrite(*this);
        // }
        assert(old->is_simple());

        // stuff available at the dst is left alone
        auto fvs = old->free_variables();
        auto old_scope = builder.vars_scope(fvs);
        if (builder.scope.contains(old_scope)) {
            return old;
        }

        // mod variables are rewritten as imported paths
        if (auto as_type = old->isa<ModVarAsType>()) {
            return builder.as_type(import_mod_var(as_type->var));
        }
        if (auto mod_var = old->isa<ModVar>()) {
            return import_mod_var(mod_var);
        }
        return old->rewrite(*this);
    }
};

const Node* ModuleBuilder::import(const Node* node) {
    auto fvs = node->free_variables();
    const Scope* node_scope = vars_scope(fvs);
    // the node is in scope already, all good
    if (scope.contains(node_scope)) {
        return node;
    }

    assert(node->is_simple());
    Importer importer(*this, *node_scope);
    return importer.instantiate(node, false);
}

const Type* ModuleBuilder::import_type(const Type* t) {
    return import(t)->as<Type>();
}

const Signature* ModuleBuilder::import_signature(const Signature* t) {
    return import(t)->as<Signature>();
}

const ModVar* ModuleBuilder::import_mod_var(const ModVar* mod_var) {
    return import(mod_var)->as<ModVar>();
}*/

void LetRecBuilder::tie_var(const Var* var) {
    scope.insert(var, nullptr);
}

void LetRecBuilder::reserve_bind(const Var* var) {
    scope.insert(var, nullptr);
    if (std::find(contents.begin(), contents.end(), var) == contents.end())
       contents.emplace_back(var);
}

void LetRecBuilder::bind(const Var* var, const Node* value) {
    assert(!finished);
    assert(value != var);
    if (auto def = artic::isa<const Def*>(value)) {
        if (def->bound_to)
            value = def->bound_to;
    }
    scope.insert(var, value);
    if (std::find(contents.begin(), contents.end(), var) == contents.end())
       contents.emplace_back(var);
}

const Scope* Builder::vars_scope(const Node::FVSet& fvs) {
    const Scope* s = &scope.root();
    for (auto fv : fvs) {
        assert(fv->binder && "fv is not scoped");
        s = unify_scopes(s, fv->binder);
    }
    return s;
}

// Helper method to allow finding the intended scope of even some partially incomplete nodes
static const Scope* get_node_scope_helper(Builder& builder, const Node* node) {
    if (auto mod_var = artic::isa<const ModVar*>(node))
        return builder.scope.find_scope(mod_var);
    if (auto mod_access = artic::isa<const ModAccess*>(node)) {
        return unify_scopes(get_node_scope_helper(builder, mod_access->mod), get_node_scope_helper(builder, mod_access->key));
    }
    auto fvs = node->free_variables();
    return builder.vars_scope(fvs);
}

Builder* Builder::find_suitable_builder(const Scope* scope, NodeKind kind) {
    Builder* dst = nullptr;
    for (Builder* b = this; b; b = b->parent) {
        if (!b->may_bind(kind))
            continue;
        if (b->scope.is_child_of(scope)) {
            dst = b;
        }
        if (&b->scope == scope) {
            dst = b;
            break;
        }
    }
    return dst;
}

std::tuple<const Var*, Builder*> Builder::locate(const Def* node) {
    const Scope* node_scope = get_node_scope_helper(*this, node);
    assert(scope.is_child_of(node_scope) && "this node cannot be scheduled here or in any parent module, it has free variables that would not be bound");

    // find the corresponding module builder
    Builder* dst = find_suitable_builder(node_scope, node->kind());

    assert(dst && "failed to find the matching builder for the dst scope");
    auto found = dst->scope.bound_defs.find(node);
    if (found != dst->scope.bound_defs.end()) {
        return { found->second, dst };
    }
    return { nullptr, dst };
}

const Var* Builder::maybe_schedule(const Node* node) {
    assert(node);
    if (auto var = artic::isa<const Var*>(node)) {
        return var;
    }
    return schedule(artic::as_dyn<const Def*>(node));
}

const Var* Builder::schedule(const Def* node, std::optional<ast::Identifier> maybe_id) {
    if (node->bound_to)
        return node->bound_to;

    auto fvs = node->free_variables();
    Builder* dst;
    if (schedulable(fvs)) {
        const Var* prev;
        std::tie(prev, dst) = locate(node);
        if (prev)
            return prev;
    } else {
        assert(false);
        dst = this;
    }

    const Var* var;
    if (auto mod_value = node->isa<ModDef>()) {
        var = mod_var(maybe_id, mod_value->signature(), false);
    } else if (auto type = node->isa<TypeDef>()) {
        var = type_var(maybe_id);
    } else if (auto value = node->isa<ValueDef>()) {
        var = value_var(std::nullopt, value->type());
    } else if (auto ctor = node->isa<CtorDef>()) {
        var = ctor_var(maybe_id, ctor->ctor_sig);
    } else if (node->isa<SigDef>()) {
        var = sig_var(maybe_id);
    } else {
        assert(false);
    }

    dst->bind(var, node);

    //dst->already_bound_here[node] = var;
    return var;
}

const TypeVar* Builder::schedule_type(const TypeDef* type, std::optional<ast::Identifier> id) {
    return schedule(type, id)->as<TypeVar>();
}

const TypeVar* Builder::maybe_schedule_type(const Type* type) {
    return maybe_schedule(type)->as<TypeVar>();
}

const ValueVar* Builder::schedule_value(const ValueDef* value, std::optional<ast::Identifier> id) {
    return schedule(value, id)->as<ValueVar>();
}

const ValueVar* Builder::maybe_schedule_value(const Value* type) {
    return maybe_schedule(type)->as<ValueVar>();
}

const ModVar* Builder::schedule_mod(const ModDef* node, std::optional<ast::Identifier> id) {
    return schedule(node, id)->as<ModVar>();
}

const ModVar* Builder::maybe_schedule_mod(const Mod* type) {
    return maybe_schedule(type)->as<ModVar>();
}

const CtorVar* Builder::schedule_ctor(const CtorDef* def, std::optional<ast::Identifier> id) {
    return schedule(def, id)->as<CtorVar>();
}

const SigVar* Builder::schedule_sig(const SigDef* node, std::optional<ast::Identifier> id) {
    return schedule(node, id)->as<SigVar>();
}

std::vector<std::tuple<const Var*, const Node*>> LetRecBuilder::expand_contents() {
    std::vector<std::tuple<const Var*, const Node*>> contents;
    for (auto var : this->contents) {
        auto val = scope.lookup_var_single(var);
        contents.emplace_back(var, val);
    }
    return contents;
}

const LetRecType* Builder::Unsafe::type_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>& contents, TypeExpr expr) {
    return builder.arena.insert<LetRecType>(builder, builder.scope, contents, expr);
}

TypeExpr LetRecBuilder::finish_type(TypeExpr expr) {
    assert(!finished);
    if (!contents.empty())
        expr = unsafe().type_let_rec(expand_contents(), expr);
    finished = true;
    return expr;
}

const LetRecMod* Builder::Unsafe::mod_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>& contents, ModExpr expr) {
    return builder.arena.insert<LetRecMod>(builder, builder.scope, contents, expr);
}

ModExpr LetRecBuilder::finish_module(ModExpr expr) {
    assert(!finished);
    if (!contents.empty())
        expr = unsafe().mod_let_rec(expand_contents(), expr);
    finished = true;
    return expr;
}

const LetRecSig* Builder::Unsafe::sig_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>& contents, SigExpr expr) {
    return builder.arena.insert<LetRecSig>(builder, builder.scope, contents, expr);
}

SigExpr LetRecBuilder::finish_signature(SigExpr expr) {
    assert(!finished);
    if (!contents.empty())
        expr = unsafe().sig_let_rec(expand_contents(), expr);
    finished = true;
    return expr;
}

const LetRecValue* Builder::Unsafe::value_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>& contents, ValueExpr expr) {
    return builder.arena.insert<LetRecValue>(builder, builder.scope, contents, expr);
}

ValueExpr LetRecBuilder::finish_value(ValueExpr expr) {
    assert(!finished);
    if (!contents.empty())
        expr = unsafe().value_let_rec(expand_contents(), expr);
    finished = true;
    return expr;
}

AbstractBuilder::AbstractBuilder(Builder& builder, std::string name)
    : Builder(builder.arena, builder.scope.new_child(name), &builder)
{}

void AbstractBuilder::register_var(const Var* var) {
    scope.insert(var, nullptr);
}

/*const ModVar* ModuleBuilder::add_in_module(const Node* node, const Key* key, bool public_interface) {
    auto var = mod_var(key, Signature::from_node(*this, node, public_interface));
    auto decl = module_->add_decl(var);
    module_->set_decl(decl, node);
    return var;
}*/

}
