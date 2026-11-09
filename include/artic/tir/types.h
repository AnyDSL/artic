#ifndef ARTIC_TYPES_H
#define ARTIC_TYPES_H

#include <cstddef>
#include <optional>
#include <string_view>
#include <ostream>

#include "artic/cast.h"
#include "artic/ast.h"
#include "artic/array.h"
#include "artic/hash.h"

#include "artic/tir/tir.h"
#include "artic/tir/module.h"

namespace thorin {

class Arena;
class Type;

} // namespace thorin

namespace artic {

struct Printer;

namespace tir {

// class Emitter;
struct TypeVar;
struct TypeApp;
struct ModVar;

template <typename T> using TypeMap = std::unordered_map<const Type*, T>;
template <typename T> using TypeVarMap = std::unordered_map<const TypeVar*, T>;
using ReplaceMap = TypeVarMap<const Type*>;

struct LetRecType;

using TypeExpr = std::variant<const LetRecType*, const TypeVar*>;
const Type* as_type(const TypeExpr&);
TypeExpr as_typeexpr(const Type*);

/// Variance for a type variable appearing in a type. It represents the
/// way the type changes when the type variable changes, with respect
/// to the subtyping relation.
enum class TypeVariance {
    Constant,
    Covariant,
    Contravariant,
    Invariant
};

/// Lower and upper bounds for type variables appearing in a type.
struct TypeBounds {
    const TypeVar* lower;
    const TypeVar* upper;

    TypeBounds& meet(Builder&, const Scope& scope, const TypeBounds&);
};

void dump_type_bounds(TypeVarMap<TypeBounds>&);

/// Base class for all types. Types should be created by a `Arena`,
/// which will hash them and place them into a set. This makes types
/// comparable via pointer equality, as long as they were created with
/// the same `Arena` object.
struct Type : virtual public Node {
    Type() {}

    NodeKind kind() const override { return NodeKind::Type; }

    using VisitTypeFn = std::function<bool(const Type*)>;
    virtual bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const;
    bool visit(const VisitTypeFn& fn) const {
        std::unordered_set<const Var*> seen;
        return visits(fn, seen);
    }
    bool contains_type_error() const;

    /// Converts this type to a Thorin type
    // virtual const thorin::Type* convert(Emitter& emitter, LazyEmitDef*) const {
    //     return convert(emitter);
    // }
    virtual const thorin::Type* convert_head(Emitter& emitter) const;
    virtual const thorin::Type* convert(Emitter&) const;
    /// Converts this type into a string that can be
    /// used as C union/structure/typedef name.
    virtual std::string stringify(Emitter&) const;

    virtual size_t order(const Scope&, std::unordered_set<const Type*>&) const;
    virtual void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const;
    virtual void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope& arg_scope, bool) const;
    virtual bool is_sized(const Scope&, std::unordered_set<const Type*>&) const;

    /// Returns the number of times a function type constructor is present in the type.
    size_t order(const Scope& scope) const {
        std::unordered_set<const Type*> seen;
        return order(scope, seen);
    }

    /// Computes the variance of the set of type variables that appear in this type.
    TypeVarMap<TypeVariance> variance(const Scope& scope, bool dir = true) const {
        TypeVarMap<TypeVariance> vars;
        variance(scope, vars, dir);
        return vars;
    }

    /// Computes the bounds of the type variables that appear in this type.
    TypeVarMap<TypeBounds> bounds(Builder& b, const Scope& scope, const TypeVar* arg, const Scope& arg_scope, bool dir = true) const {
        TypeVarMap<TypeBounds> vars;
        bounds(b, scope, vars, arg, arg_scope, dir);
        return vars;
    }

    /// Returns whether this type can be represented in memory or not.
    bool is_sized(const Scope& scope) const {
        std::unordered_set<const Type*> seen;
        return is_sized(scope, seen);
    }

    /// Returns true if this type is a sub-type of another.
    // bool subtype(const Type*) const;

    /// Returns the least upper bound between this type and another.
    // const Type* join(LetRecBuilder&, const Scope& scope, const Type*) const;

protected:
    mutable const thorin::Type* emitted = nullptr;
    friend Emitter;
};

bool is_subtype(const TypeVar* t, const TypeVar* other);

struct TypeVar final : public Type, public Var {
    void print(Printer&) const override;
    void print_head(Printer&) const override;

    const TypeVar* rebuild(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;

    bool subtype(const TypeVar*) const;
    const TypeVar* join(Builder&, const TypeVar*) const;

    bool can_bind(const Scope&, const Node*) const override;
private:
    TypeVar(Arena&, std::optional<ast::Identifier> id);

    friend class Arena;
};

struct TypeDef : public Type, virtual public Def {
    TypeDef() : Type(), Def() {}
};

/// Integer and floating-point types.
struct PrimType : public TypeDef, PrimDef {
    ast::PrimType::Tag tag;

    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

private:
    PrimType(Arena&, ast::PrimType::Tag);

    friend class Arena;
};

struct TupleType : public TypeDef, PrimDef {
    Array<const TypeVar*> args;

    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;

private:
    TupleType(Arena&, const ArrayRef<const TypeVar*>&);

    friend class Arena;
};

/// Base class for array types.
struct ArrayType : public TypeDef, PrimDef {
    const TypeVar* elem;

    ArrayType(Arena& arena, const TypeVar* elem)
        : TypeDef(), PrimDef(), elem(elem)
    {}

    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;
    void free_variables(FVSet&, Seen&) const override;

    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;
};

/// An array whose size is known at compile-time.
struct SizedArrayType : public ArrayType {
    size_t size;
    bool is_simd;

    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

private:
    SizedArrayType(Arena&, const TypeVar*, size_t, bool);

    friend class Arena;
};

/// An array whose size is not known at compile-time.
struct UnsizedArrayType : public ArrayType {
    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

private:
    UnsizedArrayType(Arena&, const TypeVar*);

    friend class Arena;
};

/// Base type for pointer types.
struct AddrType : public TypeDef, PrimDef {
    const TypeVar* pointee;
    bool is_mut;
    size_t addr_space;

    AddrType(Arena& arena, const TypeVar* pointee, bool is_mut, size_t addr_space)
        : TypeDef(), PrimDef(), pointee(pointee), is_mut(is_mut), addr_space(addr_space)
    {}

    bool equals(const Def*) const override;
    size_t hash() const override;
    void free_variables(FVSet&, Seen&) const override;

    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;
    bool is_compatible_with(const AddrType* other) const;

    const thorin::Type* convert(Emitter&) const override;

    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;
};

/// A pointer type, as the result of taking the address of an object.
struct PtrType : public AddrType {
    void print(Printer&) const override;

    const TypeVar* rewrite(Rewriter&, Builder&) const override;

    std::string stringify(Emitter&) const override;

private:
    PtrType(Arena&, const TypeVar*, bool, size_t);

    friend class Arena;
};

std::pair<const PtrType*, const TypeVar*> remove_ptr(const Scope& scope, const TypeVar* type);

/// The type of mutable identifiers or expressions.
struct RefType : public AddrType {
    void print(Printer&) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;

private:
    RefType(Arena&, const TypeVar*, bool, size_t);

    friend class Arena;
};
std::pair<const RefType*, const TypeVar*> remove_ref(const Scope& scope, const TypeVar* type);

struct ImplicitParamType : public TypeDef, PrimDef {
    const TypeVar* underlying;

    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    virtual bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;
private:
    ImplicitParamType(Arena&, const TypeVar*);

    friend class Arena;
};

/// Function type (can represent continuations when the codomain is a `NoRetType`).
struct FnType : public TypeDef, PrimDef {
    const TypeVar* dom;
    const TypeVar* codom;

    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder&, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;

private:
    FnType(Arena&, const TypeVar*, const TypeVar*);

    friend class Arena;
};

/// Bottom type: Subtype of any other type
struct BottomType : public TypeDef, PrimDef {
    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

protected:
    BottomType(Arena&);

    friend class Arena;
};

/// Top type: Supertype of any other type
struct TopType : public TypeDef, PrimDef {
    void print(Printer&) const override;
    bool equals(const Def*) const override;
    size_t hash() const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

protected:
    TopType(Arena&);

    friend class Arena;
};

/// Return type of continuations.
struct NoRetType : public BottomType {
    void print(Printer&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;

private:
    NoRetType(Arena&);

    friend class Arena;
};

/// The type of an error (syntax or type errors will produce that type).
struct TypeError : public TopType {
    void print(Printer&) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

private:
    TypeError(Arena& arena)
        : TopType(arena), Node(arena)
    {}

    friend class Arena;
};

/// Base class for user-declared types.
struct UserType : public TypeDef, NominalDef {
};

/// Base class for complex, user-declared types.
struct ComplexType : public UserType {
    ComplexType()
        : UserType()
    {}

    std::optional<size_t> find_member(const std::string_view&) const;

    virtual std::string_view member_name(size_t) const = 0;
    virtual const TypeVar* member_type(size_t) const = 0;
    virtual size_t member_count() const = 0;

    using Type::is_sized;
    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;
    void free_variables(FVSet&, Seen&) const override;
};

struct StructType : public ComplexType {
    void print(Printer&) const override;

    using UserType::convert;
    const thorin::Type* convert_head(Emitter&) const override;
    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;
    const StructType* rewrite(Rewriter&, Builder&) const override;

    std::string_view member_name(size_t) const override;
    const TypeVar* member_type(size_t) const;
    size_t member_count() const override;

    bool is_tuple_like() const;

    const ast::RecordDecl* decl;
    mutable std::vector<const TypeVar*> members;

    void validate() const;
private:
    StructType(Arena&, const ast::RecordDecl*);

    mutable std::vector<std::string> names;

    friend class Arena;
};

struct EnumType : public ComplexType {
    void print(Printer&) const override;

    using UserType::convert;;
    const thorin::Type* convert_head(Emitter&) const override;
    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;
    const EnumType* rewrite(Rewriter&, Builder&) const override;

    std::string_view member_name(size_t) const override;
    const TypeVar* member_type(size_t) const;
    size_t member_count() const override;

    const ast::EnumDecl* decl;
    mutable std::vector<const TypeVar*> members;

    // Returns true if the enumeration is only made
    // of constructors without arguments.
    bool is_trivial() const;

    void validate() const;
private:
    EnumType(Arena&, const ast::EnumDecl*);

    friend class Arena;
};

/// An application of a complex type with polymorphic parameters.
struct TypeApp : public TypeDef, public App {
    // const UserType* applied;
    // Array<const Type*> type_args;

    const TypeVar* applied() const override {
        if (App::applied())
            return App::applied()->as<TypeVar>();
        return nullptr;
    }

    void print(Printer&) const override;
    bool equals(const Def*) const override;
    //size_t hash() const override;
    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    const thorin::Type* convert(Emitter&) const override;
    std::string stringify(Emitter&) const override;

    size_t order(const Scope&, std::unordered_set<const Type*>&) const override;
    void variance(const Scope&, TypeVarMap<TypeVariance>&, bool) const override;
    void bounds(Builder& b, const Scope&, TypeVarMap<TypeBounds>&, const TypeVar*, const Scope&, bool) const override;
    bool is_sized(const Scope&, std::unordered_set<const Type*>&) const override;

private:
    TypeApp(Builder&, const CtorVar*, const ArrayRef<const Var*>&);

    friend struct Arena;
};

struct ModTypeAccess : public ModAccess, public TypeDef {
    const thorin::Type* convert(Emitter&) const override;

    bool visits(const VisitTypeFn& fn, std::unordered_set<const Var*>& seen) const override;

    bool equals(const Def*) const override;
    const TypeVar* rewrite(Rewriter&, Builder&) const override;
    void free_variables(FVSet&, Seen&) const override;

    ModTypeAccess(Builder&, const ModVar*, const Key*);
};

// this isn't a type, but it makes one!
struct TypeCtor : public Constructor {
    const Type* body() const override {
        return as_dyn<const Type*>(Constructor::body());
    }

    TypeExpr body_expr() const {
        return as_typeexpr(body());
    }

    void print(Printer&) const override;
    const Node* rewrite(Rewriter&, Builder&) const override;

    TypeCtor(Builder&, Scope&, bool, const ArrayRef<const Var*>&, TypeExpr);
};

struct LetRecType : public Type, public LetRec {
    const Type* body() const override {
        return as_dyn<const Type*>(LetRec::body());
    }

    TypeExpr body_expr() const {
        return as_typeexpr(body());
    }

    bool equals(const Node* other) const override;
    const Type* rewrite(Rewriter&, Builder&) const override;
    ;
    const thorin::Type* convert_head(Emitter&) const override;
    const thorin::Type* convert(Emitter&) const override;

    LetRecType(Builder&, Scope&, const ArrayRef<std::tuple<const Var*, const Node*>>&, TypeExpr);
};

const TypeVar* member_type(LetRecBuilder&, const TypeVar*, std::optional<size_t>);

bool is_int_type(const TypeDef*);
bool is_int_type(const TypeVar*);
bool is_float_type(const TypeDef*);
bool is_float_type(const TypeVar*);
bool is_int_or_float_type(const TypeDef*);
bool is_int_or_float_type(const TypeVar*);
bool is_prim_type(const TypeDef*, ast::PrimType::Tag);
bool is_prim_type(const TypeVar*, ast::PrimType::Tag);
const TypeVar* is_simd_type(const TypeDef*);
const TypeVar* is_simd_type(const TypeVar*);
bool is_unit_type(const TypeDef*);
bool is_unit_type(const TypeVar*);
inline bool is_bool_type(const TypeDef* type) { return is_prim_type(type, ast::PrimType::Bool); }
inline bool is_bool_type(const TypeVar* type) { return is_prim_type(type, ast::PrimType::Bool); }

const Type* lookup_type_var_single(const Scope&, const TypeVar*);
std::tuple<const TypeVar*, const TypeDef*> lookup_type_var(const Scope&, const TypeVar*);

template <typename T = TypeDef>
const T* match_type_var(const Scope& scope, const TypeVar* var) {
    auto [_, def] = lookup_type_var(scope, var);
    if (def) {
        const T* is_t = def->isa<T>();
        if (is_t)
            return is_t;
        if (auto type_app = def->isa<TypeApp>(); type_app && type_app->applied()) {
            return match_type_var<T>(scope, type_app->applied());
        }
    }
    return nullptr;
}

const TypeDef* resolve_type_var(const Scope&, const TypeVar*);

std::tuple<const TypeVar*, const Scope&> enter_type_expr_generic(const Scope&, TypeExpr);

template <typename T = TypeDef>
std::tuple<const T*, const TypeVar*, const Scope&> match_type_expr(const Scope& s, TypeExpr expr) {
    auto [var1, scope] = enter_type_expr_generic(s, expr);
    auto [var, def] = lookup_type_var(scope, var1);
    if (def) {
        if (auto t = def->isa<T>())
            return { t, var, scope };
    }
    return { nullptr, var, scope };
}

std::tuple<const TypeApp*, const TypeVar*, const Scope&> match_type_app_unapplied_generic(const Scope&, const TypeVar*);

template <typename T = Type>
std::tuple<const TypeApp*, const T*, const Scope&> match_type_app_unapplied(const Scope& scope, const TypeVar* type) {
    auto [app, t, s] = match_type_app_unapplied_generic(scope, type);
    return { app, match_type_var<T>(s, t), s };
}

} // namespace tir

} // namespace artic

#endif // ARTIC_TYPES_H
