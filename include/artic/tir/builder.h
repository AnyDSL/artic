#ifndef ARTIC_TIR_ARENA_H
#define ARTIC_TIR_ARENA_H

#include "artic/tir/tir.h"
#include "artic/tir/type.h"
#include "artic/tir/value.h"
#include "artic/tir/signature.h"
#include "artic/tir/module.h"

namespace artic {

namespace tir {

struct Builder;
struct LetRecBuilder;
struct ExprBuilder;

/// Hash table containing all types.
class Arena {
public:
    Arena();
    Arena(const Arena&) = delete;
    ~Arena();

private:
    template <typename T, typename... Args>
    const T* insert(Args&&... args) {
        T* t = new T(std::forward<Args>(args)...);
        if (auto it = types_.find(t); it != types_.end()) {
            delete t;
            return artic::as_dyn<const T*>(*it);
        }
        auto [it, _] = types_.emplace(t);
        return artic::as_dyn<const T*>(*it);
    }

    struct HashNode {
        size_t operator () (const Node* type) const {
            return type->hash();
        }
    };
    struct CompareNodes {
        bool operator () (const Node* left, const Node* right) const {
            return left->equals(right);
        }
    };
    std::unordered_set<const Node*, HashNode, CompareNodes> types_;
    std::vector<std::unique_ptr<Scope>> roots_;

    const BottomType* bottom_type_ = nullptr;
    const TopType*    top_type_    = nullptr;
    const NoRetType*  no_ret_type_ = nullptr;
    const TypeError*  type_error_  = nullptr;

    size_t next_gid = 0;
    size_t alloc_gid() {
        return next_gid++;
    }

    friend Node;
    friend Builder;
    friend LetRecBuilder;
    friend ExprBuilder;
};

struct Type;

struct Builder : public artic::Cast<Builder> {
    Arena& arena;
    Scope& scope;
    Builder* parent;

protected:
    Builder(Arena& arena, Scope& scope, Builder* parent)
        : arena(arena), scope(scope), parent(parent), unsafe_(*this)
    {}
public:
    Builder(const Builder&) = delete;
    virtual ~Builder() {}

    void reparent(Builder&);

    const Scope* vars_scope(const Node::FVSet& fvs);

    LetRecBuilder& enclosing_let_rec();
    ExprBuilder& enclosing_expr();


    const CtorVar* ctor_ctor(Scope&, bool, const ArrayRef<const Var*>&, CtorExpr);

    // Signatures
    const SigVar* sig_var(std::optional<ast::Identifier> id);
    const SigVar* module_signature(bool, std::unordered_map<const Key*, const SigVar*>&&, std::unordered_set<const SigVar*>&&);
    const SigVar* module_signature(std::unordered_map<const Key*, const Var*>&& decls, std::unordered_set<const SigVar*>&&, const ast::ModDecl* decl);
    const SigVar* value_signature(const TypeVar*);
    const SigVar* type_signature(const TypeVar*);
    const SigVar* ctor_signature(const ArrayRef<NodeKind>&, std::variant<const SigVar*, NodeKind>);
    const CtorVar* sig_ctor(Scope&, const ArrayRef<const Var*>&, SigExpr);
    const SigVar* incomplete_sig(const CtorVar*);
    const SigVar* sig_app(const CtorVar*, const ArrayRef<const Var*>&);
    const SigVar* sig_error();

    // Modules
    const ModVar* mod_var(std::optional<ast::Identifier> id, const SigVar*);
    const ModVar* module(std::unordered_map<const Key*, const Var*>&&, std::unordered_set<const SigVar*>&&, const ast::ModDecl* = nullptr);
    const CtorVar* mod_ctor(Scope&, const ArrayRef<const Var*>&, ModExpr);
    const ModVar* mod_app(const CtorVar*, const ArrayRef<const Var*>&);
    const ModVar* mod_mod_access(const ModVar*, const Key*);
    const ModVar* mod_cast(const SigVar*, const ModVar*);
    const ModVar* mod_error();
    const Var* mod_access(const ModVar*, const Key*);

    // Types
    const TypeVar* type_var(std::optional<ast::Identifier> id);
    const TypeVar* mod_type_access(const ModVar*, const Key*);
    const TypeVar* type_app(const CtorVar*, const ArrayRef<const Var*>&);
    const TypeVar* prim_type(ast::PrimType::Tag);
    const TypeVar* bool_type();
    const TypeVar* unit_type();
    const TypeVar* tuple_type(const ArrayRef<const TypeVar*>&);
    const TypeVar* sized_array_type(const TypeVar*, size_t, bool);
    const TypeVar* unsized_array_type(const TypeVar*);
    const TypeVar* ptr_type(const TypeVar*, bool, size_t);
    const TypeVar* ref_type(const TypeVar*, bool, size_t);
    const TypeVar* implicit_param_type(const TypeVar*);
    const TypeVar* fn_type(const TypeVar*, const TypeVar*);
    const TypeVar* cn_type(const TypeVar*);
    const TypeVar* bottom_type();
    const TypeVar* top_type();
    const TypeVar* no_ret_type();
    const TypeVar* type_error();
    const CtorVar* type_ctor(Scope&, bool, const ArrayRef<const Var*>&, TypeExpr);

    // Values
    const ValueVar* value_var(std::optional<ast::Identifier> id, const TypeVar*);
    const ValueVar* value_app(const CtorVar*, const ArrayRef<const Var*>&);
    const ValueVar* mod_value_access(const ModVar*, const Key*);
    const ValueVar* unit();
    const ValueVar* agg(const TypeVar*, const ArrayRef<const ValueVar*>&);
    const ValueVar* tuple(const ArrayRef<const ValueVar*>&);
    const ValueVar* repeat(const TypeVar*, const ValueVar*);
    const ValueVar* variant(const TypeVar*, size_t, const ValueVar*);
    const ValueVar* typed_literal(Literal, const TypeVar*);
    const ValueVar* undef(const TypeVar*);
    const ValueVar* error_value(const TypeVar*);
    const ValueVar* error_value();
    const CtorVar* value_ctor(Scope&, const ArrayRef<const Var*>&, ValueExpr);

    // Misc
    const CtorVar* ctor_var(std::optional<ast::Identifier> id, const SigVar*);

    // Binding stuff
    const TypeVar* schedule_type(const TypeDef*, std::optional<ast::Identifier> = std::nullopt);
    const ValueVar* schedule_value(const ValueDef*, std::optional<ast::Identifier> = std::nullopt);
    const ModVar* schedule_mod(const ModDef*, std::optional<ast::Identifier> = std::nullopt);
    const CtorVar* schedule_ctor(const CtorDef*, std::optional<ast::Identifier> = std::nullopt);
    const SigVar* schedule_sig(const SigDef*, std::optional<ast::Identifier> = std::nullopt);

    const TypeVar* maybe_schedule_type(const Type*);
    const ValueVar* maybe_schedule_value(const Value*);
    const ModVar* maybe_schedule_mod(const Mod*);

    virtual bool may_bind(NodeKind) { return true; }
    virtual void bind(const Var*, const Node*) = 0;

    const Var* maybe_schedule(const Node*);
    const Var* schedule(const Def*, std::optional<ast::Identifier> = std::nullopt);

    /*template<typename T, typename Fn>
    T with_expr_scope(Fn f) {
        T r;
        run_expr_scope([&](auto& expr) {
            r = f(expr);
        });
        return r;
    }

    const Value* yield_expr_scope(const std::function<const Value*(ExprBuilder&)>& f);
    void run_expr_scope(const std::function<void(ExprBuilder&)>& f);*/

    std::tuple<const Var*, Builder*> locate(const Def*);

    Builder* find_suitable_builder(const Scope*, NodeKind);

    std::vector<std::unique_ptr<Builder>> children;

    // un-scheduled node ctors where you should probably used the scheduled version instead!
    struct Unsafe {
        const Key* decl_key(const std::string&);

        const PrimType*          prim_type(ast::PrimType::Tag);
        const PrimType*          bool_type();
        const TupleType*         unit_type();
        const TupleType*         tuple_type(const ArrayRef<const TypeVar*>&);
        const SizedArrayType*    sized_array_type(const TypeVar*, size_t, bool);
        const UnsizedArrayType*  unsized_array_type(const TypeVar*);
        const PtrType*           ptr_type(const TypeVar*, bool, size_t);
        const RefType*           ref_type(const TypeVar*, bool, size_t);
        const ImplicitParamType* implicit_param_type(const TypeVar*);
        const FnType*            fn_type(const TypeVar*, const TypeVar*);
        const FnType*            cn_type(const TypeVar*);
        const BottomType*        bottom_type();
        const TopType*           top_type();
        const NoRetType*         no_ret_type();
        const TypeError*         type_error();
        const StructType*        struct_type(const ast::RecordDecl*);
        const EnumType*          enum_type(const ast::EnumDecl*);

        const SigError* sig_error();
        const ModError* mod_error();

        const ConstructorConstructor* ctor_ctor(Scope&, bool, const ArrayRef<const Var*>&, CtorExpr);
        const LetRecCtor* ctor_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>&, CtorExpr);
        // const CtorApp* ctor_app(const CtorVar*, const ArrayRef<const Var*>&);

        const Module* module(std::unordered_map<const Key*, const Var*>&&, const SigVar*, const ast::ModDecl* = nullptr);
        const ModCtor* mod_ctor(Scope&, const ArrayRef<const Var*>&, ModExpr);
        const ModApp* mod_app(const CtorVar*, const ArrayRef<const Var*>&);
        const Mod* mod_mod_access(const ModVar*, const Key*);
        const ModCast* mod_cast(const SigVar*, const ModVar*);
        const LetRecMod* mod_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>&, ModExpr);

        const ModTypeAccess* mod_type_access(const ModVar*, const Key*);
        const LetRecType* type_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>&, TypeExpr);
        const TypeCtor* type_ctor(Scope&, bool, const ArrayRef<const Var*>&, TypeExpr);
        const TypeApp* type_app(const CtorVar*, const ArrayRef<const Var*>&);

        const ModSignature* module_signature(bool, std::unordered_map<const Key*, const SigVar*>&&, std::unordered_set<const SigVar*>&&);
        const ValueSignature* value_signature(const TypeVar*);
        const TypeSignature* type_signature(const TypeVar*);
        const CtorSignature* ctor_signature(const ArrayRef<NodeKind>&, std::variant<const SigVar*, NodeKind>);
        const SignatureConstructor* sig_ctor(Scope&, const ArrayRef<const Var*>&, SigExpr);
        const IncompleteSignature* incomplete_sig(const CtorVar*);
        const SigApp* sig_app(const CtorVar*, const ArrayRef<const Var*>&);
        const LetRecSig* sig_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>&, SigExpr);

        const Value* mod_value_access(const ModVar*, const Key*);
        const LetRecValue* value_let_rec(const ArrayRef<std::tuple<const Var*, const Node*>>&, ValueExpr);
        const ValueCtor* value_ctor(Scope&, const ArrayRef<const Var*>&, ValueExpr);

        const LocalVariable* local_variable(const TypeVar*);
        const Function* function(const ValueVar*, Scope&, const TypeVar* codom, const ast::FnDecl*);

        const GlobalVariable* global_variable(const TypeVar*, bool is_mut, std::optional<ValueExpr>&&, const ast::StaticDecl*);
        const TypedLiteral* typed_literal(Literal, const TypeVar*);
        const Undef* undef(const TypeVar*);
        const ErrorValue* error_value(const TypeVar*);
        const ErrorValue* error_value();
        const ValueApp* value_app(const CtorVar*, const ArrayRef<const Var*>&);

        const Value* call(const ValueVar* callee, const ValueVar* arg);
        const Agg* agg(const TypeVar*, const ArrayRef<const ValueVar*>&);
        const Unit* unit();
        const Agg* tuple(const ArrayRef<const ValueVar*>&);
        const Repeat* repeat(const TypeVar*, const ValueVar*);
        const Value* extract(const ValueVar*, const ValueVar*);
        const Value* insert(const ValueVar*, const ValueVar*, const ValueVar*);
        const Value* proj(const ValueVar*, const ValueVar*);

        const Variant* variant(const TypeVar*, size_t, const ValueVar*);
        const Value* variant_index(const ValueVar*);
        const Value* variant_extract(const ValueVar*, size_t);

        const Value* implicit_cast(const ValueVar*, const TypeVar*);
        const Value* cast(const ValueVar*, const TypeVar*);

        const Value* unop(ast::UnaryExpr::Tag, const ValueVar*);
        const Value* binop(ast::BinaryExpr::Tag, const ValueVar*, const ValueVar*);

        const Value* memop(MemOp::Tag, const ValueVar*, const ArrayRef<const ValueVar*>&);
        const Value* builtin(Builtin::Tag, const ArrayRef<const Var*>&);
        const Value* mathop(thorin::MathOpTag, const ArrayRef<const ValueVar*>&);
        /// The name fits.
        const Asm* ass(std::string src, const ArrayRef<Asm::Constr>&, const ArrayRef<Asm::Constr>&, const ArrayRef<std::string>&, const ArrayRef<std::string>&);

        const Control* control(const Function*);
        const Branch* branch(const ValueVar*, const Function*, const Function*);
        const Match::Ptrn* trivial_match_ptrn(const TypeVar*);
        const Match::Ptrn* variant_match_ptrn(const TypeVar*, size_t, const Match::Ptrn*);
        const Match::Ptrn* compound_match_ptrn(const TypeVar*, const ArrayRef<std::tuple<size_t, const Match::Ptrn*>>&, const Match::Ptrn*);
        const Match::Ptrn* literal_match_ptrn(const TypeVar*, Literal, const Match::Ptrn*);
        const Match* match(const Loc&, const ValueVar*, Array<Match::Case>&&);
        const Switch* switch_(const ValueVar*, const Function*, Array<Switch::Case>&&);

    private:
        Builder& builder;
        Arena& arena;
        Unsafe(Builder& builder) : builder(builder), arena(builder.arena) {}
        friend Builder;
    } unsafe_;

    Unsafe& unsafe() { return unsafe_; }
};

struct LetRecBuilder : public Builder {
    LetRecBuilder(Builder&, std::string);
    LetRecBuilder(Root&);
    ~LetRecBuilder();

    void tie_var(const Var*);
    void reserve_bind(const Var*);
    void bind(const Var*, const Node*) override;

    TypeExpr finish_type(TypeExpr);
    ModExpr finish_module(ModExpr);
    ValueExpr finish_value(ValueExpr);
    SigExpr finish_signature(SigExpr);
    CtorExpr finish_ctor(CtorExpr);

private:
    std::vector<std::tuple<const Var*, const Node*>> expand_contents();

    bool finished = false;
    std::vector<const Var*> contents;
    //std::vector<std::tuple<const Var*, const Node*>> contents;
    friend ast::StructDecl;
    friend Rewriter;
};

struct ExprBuilder : public Builder {
    ExprBuilder(Builder&, std::string);

    bool may_bind(NodeKind) override;
    void bind(const Var*, const Node*) override;

    void add_binding(const ValueVar*, const Value*);

    /// Accepts either a ValueVar or a ValueDef
    const ValueVar* bind_value(const Value*);

    const ValueVar* local_variable(const TypeVar*);

    const ValueVar* extract(const ValueVar*, const ValueVar*);
    const ValueVar* proj(const ValueVar*, const ValueVar*);
    const ValueVar* insert(const ValueVar*, const ValueVar*, const ValueVar*);

    const ValueVar* call(const ValueVar* callee, const ValueVar* arg);

    const ValueVar* variant_index(const ValueVar*);
    const ValueVar* variant_extract(const ValueVar*, size_t);

    const ValueVar* implicit_cast(const ValueVar*, const TypeVar*);
    const ValueVar* cast(const ValueVar*, const TypeVar*);

    const ValueVar* unop(ast::UnaryExpr::Tag, const ValueVar*);
    const ValueVar* binop(ast::BinaryExpr::Tag, const ValueVar*, const ValueVar*);

    const ValueVar* memop(MemOp::Tag, const ValueVar*, const ArrayRef<const ValueVar*>&);
    const ValueVar* builtin(Builtin::Tag, const ArrayRef<const Var*>&);
    const ValueVar* mathop(thorin::MathOpTag, const ArrayRef<const ValueVar*>&);
    const ValueVar* ass(std::string src, const ArrayRef<Asm::Constr>&, const ArrayRef<Asm::Constr>&, const ArrayRef<std::string>&, const ArrayRef<std::string>&);

    const ValueVar* control(const Function*);

    /// Finish the expression and make it yield this value
    ValueExpr finish(ValueExpr);

    /// Finish the expression and make it yield unit
    ValueExpr finish_unit();

    ValueExpr finish_tailcall(const ValueVar*, const ValueVar*);
    ValueExpr finish_match(const Loc&, const ValueVar*, Array<Match::Case>&&);
    /// Finish the expression and make it do a branch last, yielding NoRet
    ValueExpr finish_branch(const ValueVar*, const Function*, const Function*);
private:

    bool finished = false;
    std::vector<Seq::Bind> seq;
    friend Seq;
    friend TypeChecker;
};

struct AbstractBuilder : public Builder {
    AbstractBuilder(Builder&, std::string);

    bool may_bind(NodeKind _) override { return false; }
    void bind(const Var*, const Node*) override {
        assert(false);
    }

    void register_var(const Var*);
};

}

}

#endif
