#ifndef ARTIC_CHECK_H
#define ARTIC_CHECK_H

#include <unordered_set>
#include <optional>

#include "artic/ast.h"
#include "artic/core.h"
#include "artic/tir/type.h"
#include "artic/tir/builder.h"
#include "artic/tir/passes.h"
#include "artic/log.h"
#include "artic/array.h"

namespace artic {

using namespace tir;

/// Utility class to perform bidirectional type checking.
class TypeChecker : public Logger {
public:
    TypeChecker(Log& log, CoreDeclarations& core_declarations)
        : Logger(log), core_declarations(core_declarations)
    {}

    CoreDeclarations& core_declarations;
    std::unique_ptr<Root> root;
    Arena& arena() { return *root->arena; }

    /// Performs type checking on a whole program.
    /// Returns a TIR module on success, otherwise null.
    std::unique_ptr<Root> run(ast::ModDecl&);

    // Should be called to avoid infinite recursion
    // when inferring the type of recursive declarations
    // such as functions/structures/enumerations.
    bool enter_decl(const ast::Decl*);
    void exit_decl(const ast::Decl*);

    // void add_decl_to_parent_mod_sig(const ast::NamedDecl*);

    bool should_report_error(const Type*);

    void incompatible_types(const Loc&, const Type*, const Type*, const std::string_view& = "type");
    void incompatible_type(const Loc&, const std::string_view&, const Type*);
    void type_expected(const Loc&, const Type*, const std::string_view&);
    void expected(const Loc&, const Node*, const std::string_view&);
    void expected(const Loc&, const std::string_view&);
    void unknown_member(const Loc&, const UserType*, const std::string_view&);
    void unknown_module_member(const Loc&, const ast::Path::Elem::Inferred&, const std::string_view&);
    void cannot_infer(const Loc&, const std::string_view&);
    void unreachable_code(const Loc&, const Loc&, const Loc&);
    void mutable_expected(const Loc&);
    void bad_arguments(const Loc&, const std::string_view&, size_t, size_t);
    void invalid_cast(const Loc&, const Type*, const Type*);
    void invalid_simd(const Loc&, const Type*);
    void invalid_ptrn(const Loc&, bool);
    void invalid_constraint(const Loc&, const TypeVar*, const TypeVar*, const TypeVar*, const TypeVar*);
    void invalid_attr(const Loc&, const std::string_view&);
    void unsized_type(const Loc&, const Type*);

    const TypeVar* expect(const Loc&, const TypeVar*, const TypeVar*);

    const ValueVar* deref(ExprBuilder&, Ptr<ast::Expr>&);
    const ValueVar* coerce(ExprBuilder&, ast::Expr*, const TypeVar*);
    const TypeVar* try_coerce(ExprBuilder&, const Scope&, Ptr<ast::Expr>&, const TypeVar*);
    const TypeVar* join(Builder&, Ptr<ast::Expr>&, Ptr<ast::Expr>&, ExprBuilder&, ExprBuilder&);

    const tir::Var* infer_mod_decl(ast::Decl&);
    const tir::Var* infer_mod_head(ast::ModDecl&);
    const tir::ModVar* infer_module(LetRecBuilder&, ast::Type& ast);

    const tir::Key* infer_key(ast::NamedDecl&);
    const tir::Key* infer_key(const ast::Identifier&);
    const tir::Key* infer_key(const std::string&);

    const tir::ValueVar* infer_expr(ExprBuilder&, ast::Expr& ast);
    const tir::ValueVar* check_expr(ExprBuilder&, ast::Expr&, const TypeVar*);
    const tir::ValueVar* infer_stmt(ExprBuilder&, ast::Stmt& ast);
    const tir::ValueVar* check_stmt(ExprBuilder&, ast::Stmt&, const TypeVar*);
    /// Filters always have bool as their type.
    const tir::ValueVar* check_filter(ExprBuilder&, ast::Filter&);

    const tir::Var* infer_constant(LetRecBuilder&, ast::Expr&);
    //const tir::Var* check_constant(LetRecBuilder&, ast::Expr&);

    const tir::TypeVar* infer_type(LetRecBuilder&, ast::Type& ast);
    const tir::TypeVar* infer_field(ast::FieldDecl&);
    const tir::Var* infer_option(ast::OptionDecl&, std::unique_ptr<PolyParamsInfer>&);


    const tir::TypeVar* infer_ptrn_expr_together(ExprBuilder&, ast::Ptrn&, Ptr<ast::Expr>&);
    const tir::TypeVar* check_ptrn(LetRecBuilder&, ast::Ptrn&, const TypeVar*);
    const tir::TypeVar* infer_ptrn(LetRecBuilder&, ast::Ptrn& ast);

    const tir::ValueVar* infer_ptrn_decl(LetRecBuilder&, ast::PtrnDecl& ast);
    const tir::ValueVar* check_ptrn_decl(LetRecBuilder&, ast::PtrnDecl& ast, const TypeVar*);

    const tir::Var* check_poly_param(Builder&, ast::PolyParam& ast, const Var*);
    // const tir::ModVar* check_type_param(ast::TypeParam& ast, const Type*);

    const tir::ValueVar* infer(Builder&, const Loc&, const Literal&);
    const tir::ValueVar* check(Builder&, const Loc&, const Literal&, const TypeVar*);

    std::unique_ptr<PolyParamsInfer> infer_poly_params(Builder&, const Ptr<ast::PolyParamList>&);

    /// Explores a pattern recursively and makes sure the body is wrapped in Bind nodes that extract the value of each sub-pattern
    void bind_ptrn_params(Builder&, ExprBuilder&, ast::Ptrn&, const ValueVar*, bool = true);

    const Match::Ptrn* convert_ptrn(Builder&, const ast::Ptrn&);

    const ValueVar* build_block(ExprBuilder&, ast::BlockExpr&, const TypeVar* expected, size_t i);

    ValueExpr build_fn_body(Builder&, const ValueVar* param, ast::FnExpr& fn, const tir::TypeVar* codom);
    ValueExpr build_fn_filter(Builder&, const ValueVar* param, ast::FnExpr& fn);
    using SetTypeFn = std::function<void(const tir::TypeVar*)>;
    using IfBuilderFn = std::function<void(const SetTypeFn&, ExprBuilder& true_builder, ExprBuilder& else_builder)>;
    const ValueVar* build_if(ExprBuilder&, const ast::IfExpr& expr, const IfBuilderFn&);

    using InnerLoopBuilderFn = std::function<ValueExpr(Builder&, const SetTypeFn&, const ValueVar* continue_param, const ValueVar* loop_param)>;
    using BuildInnerLoopFn = std::function<const Function*(Builder&, const TypeVar*, const InnerLoopBuilderFn&)>;
    using LoopBuilderFn = std::function<ValueExpr(Builder&, SetTypeFn, const BuildInnerLoopFn&)>;
    const ValueVar* build_loop(ExprBuilder&, ast::LoopExpr& loop, const std::string&, const LoopBuilderFn&);

    void infer_fn_attrs(const ast::FnDecl* fn_decl, const Function* fn, Builder& fn_builder);
    void infer_global_attrs(const ast::StaticDecl* decl, const GlobalVariable* fn);

    ValueExpr with_expr_scope (Builder&, NominalLoc, const std::function<ValueExpr(ExprBuilder&)>& f);
    ValueExpr yield_expr_scope(Builder&, NominalLoc, const std::function<ValueExpr(ExprBuilder&)>& f);

    const Function* build_fn(Builder&, NominalLoc, const ValueVar* param, const std::function<ValueExpr(AbstractBuilder&)>&);
    const Function* build_fn(Builder&, NominalLoc, const std::function<ValueExpr(AbstractBuilder&, const std::function<void(const ValueVar*)>&)>&);

    const Var* maybe_polymorphic(LetRecBuilder&, NominalLoc loc, bool, const ast::Identifier&, std::unique_ptr<PolyParamsInfer>&, NodeKind, const std::function<const Var*(LetRecBuilder&, const Var*&, const std::function<void(const Var*)>&)>&);
    //Array<const Var*> duplicate_params(Builder&, const ArrayRef<const Var*>&);

    const ModVar* find_valid_impl(const Loc& loc, const SigVar*, UnifyState&, std::shared_ptr<SymbolTable>);

    template <typename CheckFn, typename Fields>
    bool check_fields(
        const Loc&, LetRecBuilder&, const StructType*, const TypeVar*,
        const Fields&, CheckFn&, const std::string_view&,
        bool = false, bool = false);

    void check_block(const Loc&, const PtrVector<ast::Stmt>&, bool);

    const ValueVar* addr_of(ExprBuilder& , const Loc&, const ValueVar*);
    const ValueVar* cast_pointers(ExprBuilder&, const Loc&, const ValueVar*, const TypeVar* from_type, const AddrType* from_addr_type, const TypeVar* to_type, const AddrType* to_addr_type);
    const tir::ValueVar* implicit_cast(ExprBuilder&, const Loc&, const ValueVar*, const TypeVar*);

    /// The type of an attribute.
    struct AttrCase {
        std::string name;
        enum LiteralType { Integer, String } lit_type;
        const std::function<void(ast::LiteralAttr&)>* f_lit = nullptr;
        const std::function<void(ast::PathAttr&)>* f_path = nullptr;
        const std::function<void(ast::NamedAttr&)>* f_named = nullptr;

        AttrCase(std::string name, const std::function<void(ast::NamedAttr&)>& f) : name(name), f_named(&f) {}
        AttrCase(std::string name, const std::function<void(ast::PathAttr&)>& f) : name(name), f_path(&f) {}
        AttrCase(std::string name, LiteralType lit_type, const std::function<void(ast::LiteralAttr&)>& f) : name(name), lit_type(lit_type), f_lit(&f) {}
    };
    bool check_attrs(const ast::NamedAttr&, const ArrayRef<AttrCase>&);
    bool check_filter(const Scope&, const ast::Expr&);
    void check_refutability(const ast::Ptrn&, bool);

    template <typename InferElems>
    const TypeVar* infer_array(Builder&, const Loc&, const std::string_view&, size_t, bool, const InferElems&);
    template <typename CheckElems>
    const TypeVar* check_array(Builder&, const Loc&, const std::string_view&, const TypeVar*, size_t, bool, const CheckElems&);

    const TypeVar* infer_record_type(Builder&, const TypeVar*, const TypeApp*, const StructType*, std::optional<size_t>&);

    size_t resolve_integer_constant(const Scope&, const Loc&, const ValueVar*, const ast::Node*, const std::string_view&);

    std::unordered_set<const tir::TypeVar*> nominal_types_;
private:
    std::unordered_set<const ast::Decl*> decls_;
    LetRecBuilder* root_builder = nullptr;

    friend ast::ModDecl;
    friend ast::BlockExpr;
    friend ast::FnExpr;
};

struct PolyParamsInfer {
    LetRecBuilder& base;
    PolyParamsInfer(LetRecBuilder& base) : base(base) {
        next();
    }

    LetRecBuilder* builder = &base;
    struct Frame {
        std::vector<const Var*> params;
        AbstractBuilder abstract;
        LetRecBuilder letrec;
        Frame(Builder&);

        void add(const Var* param) {
            params.push_back(param);
            abstract.register_var(param);
        }
    };
    std::vector<std::unique_ptr<Frame>> frames;

    void next() {
        frames.emplace_back(std::make_unique<Frame>(*builder));
        builder = &frames.back()->letrec;
    }

    LetRecBuilder* get_builder(int idx) {
        if (idx < 0) {
            assert(idx == -1);
            return &base;
        }
        return &frames[idx]->letrec;
    }

    std::vector<const Var*> as_args() const;

    const SigVar* build_ctor_signature(int start, NodeKind);
    const CtorVar* build_ctor_chain(NominalLoc, int, const CtorVar* expr);
    const CtorVar* build_ctor(NominalLoc, const ModVar*);
    const CtorVar* build_ctor(NominalLoc, const SigVar*);
    const CtorVar* build_ctor(NominalLoc, const TypeVar*, bool);
    const CtorVar* build_ctor(NominalLoc, const ValueVar*);
};

} // namespace artic

#endif // ARTIC_CHECK_H
