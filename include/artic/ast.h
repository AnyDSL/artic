#ifndef ARTIC_AST_H
#define ARTIC_AST_H

#include <memory>
#include <vector>
#include <variant>
#include <optional>
#include <unordered_map>

#include "artic/arena.h"
#include "artic/loc.h"
#include "artic/log.h"
#include "artic/cast.h"
#include "artic/token.h"
#include "artic/symbol.h"

namespace thorin {
    class Def;
    class Continuation;
}

namespace artic {

namespace tir {
    struct Node;
    struct Type;
    struct Value;
    struct StructType;
    struct Module;
    struct Key;
    struct Var;
    struct Function;
    struct ModVar;
    struct TypeVar;
    struct ValueVar;
    struct SigVar;
    struct Builder;
    struct LetRecBuilder;
    struct ExprBuilder;
    struct AbstractBuilder;
    enum class NodeKind;
}

//struct Type;
struct Printer;
class NameBinder;
class TypeChecker;
struct PolyParamsInfer;

template <typename T> using Ptr = arena_ptr<T>;
template <typename T> using PtrVector = std::vector<Ptr<T>>;

namespace ast {

/// Identifier with its location in the file
struct Identifier {
    Loc loc;
    std::string name;

    Identifier() {}
    Identifier(const Loc& loc, std::string&& name)
        : loc(loc), name(std::move(name))
    {}
};

/// Base class for all AST nodes.
struct Node : public Cast<Node> {
    /// Location of the node in the source file.
    Loc loc;

    mutable bool bound = false;

    /// IR definition assigned after IR emission.
    mutable const thorin::Def* def = nullptr;

    /// List of attributes associated with the node.
    Ptr<struct AttrList> attrs;

    Node(const Loc& loc)
        : loc(loc)
    {}

    Node(Node&&) = default;

    virtual ~Node() {}

    /// Binds identifiers to AST nodes.
    virtual void bind(NameBinder&) = 0;
    /// Prints the node with the given formatting parameters.
    virtual void print(Printer&) const = 0;

    /// Prints the node on the console, for debugging.
    void dump() const;
};

log::Output& operator << (log::Output&, const Node&);

// Base AST nodes ------------------------------------------------------------------

struct ModDecl;
struct RecDeclsStmt;

/// Base class for all declarations.
struct Decl : public Node {
    Decl(const Loc& loc) : Node(loc) {}

    /// Set to true if this declaration is at the top level of a module.
    bool is_top_level = false;

    ModDecl* enclosing_module = nullptr;
    RecDeclsStmt* enclosing_stmt = nullptr;

    /// The variable the decl was bound to
    mutable const tir::Var* var = nullptr;
    /// Used to access the parent builder scope when inferring Options and Fields
    mutable tir::LetRecBuilder* builder = nullptr;

    /// Infers the type of the node.
    virtual const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&);
    /// Checks that the node types and has the given type.
    // virtual const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*);

    /// Binds the declaration to its AST node, without entering sub-AST nodes.
    virtual void bind_head(NameBinder&) {}
};

/// Base class for types.
struct Type : public Node {
    Type(const Loc& loc) : Node(loc) {}

    /// The simple type correspond to this type
    mutable const tir::TypeVar* type = nullptr;

    /// Infers the type of the node.
    virtual const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) = 0;
    /// Checks that the node types and has the given type.
    // virtual const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*);

    bool is_tuple() const;
};

/// Base class for statements.
struct Stmt : public Node {
    Stmt(const Loc& loc) : Node(loc) {}

    /// Simple value correspond to this statement
    mutable const tir::ValueVar* value = nullptr;

    /// Returns true if the statement is changes the control-flow.
    virtual bool is_jumping() const = 0;
    /// Returns true if the statement must end with a semicolon.
    virtual bool needs_semicolon() const = 0;
    /// Returns true if the statement has a side effect.
    virtual bool has_side_effect() const = 0;

    /// Infers the type of the node.
    virtual const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) = 0;
    /// Checks that the node types and has the given type.
    virtual const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) = 0;
};

/// Base class for expressions.
struct Expr : public Node {
    Expr(const Loc& loc) : Node(loc) {}

    /// Simple value correspond to this expression
    mutable const tir::ValueVar* value = nullptr;

    bool is_tuple() const;

    /// Infers the type of the node.
    virtual const tir::Var* infer(TypeChecker&, tir::ExprBuilder&);
    /// Checks that the node types and has the given type.
    virtual const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*);
    // const tir::Var* check(TypeChecker&, const tir::TypeVar*) override;

    /// Records the fact that this expression is written to.
    virtual void write_to() const {}

    /// Returns true if the expression changes control-flow.
    virtual bool is_jumping() const { return false; }
    /// Returns true if the expression has a side effect.
    virtual bool has_side_effect() const { return false; }
    /// Returns true if the expression has a side effect.
    virtual bool is_constant() const { return false; }
};

struct IdPtrn;

/// Pattern: An expression which does not need evaluation.
struct Ptrn : public Node {
    Ptrn(const Loc& loc) : Node(loc) {}

    Ptr<Expr> as_expr;

    /// Contains the type this pattern matches to
    mutable const tir::TypeVar* type = nullptr;

    bool is_tuple() const;

    /// Infers the type of the pattern.
    virtual const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&);
    /// Checks that the pattern types and has the given type.
    virtual const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*);

    /// Rewrites the pattern into an expression
    virtual const Expr* to_expr(Arena&) { return as_expr.get(); }
};

// Path ----------------------------------------------------------------------------

struct StaticDecl;

/// A path of the form A[T1, ..., TN]:: ... ::Z[U1, ..., UN]
struct Path : public Node {
    struct FnCallInferenceContext {
        Ptr<Expr>& arg;
        tir::ExprBuilder& callsite_builder;
        const tir::TypeVar* ret_type;
    };

    struct Elem {
        Loc loc;
        Identifier id;
        PtrVector<Type> args;

        // These members are set during type-checking
        struct Inferred {
            const tir::Var* var = nullptr;
            NamedDecl* decl = nullptr;
            ModDecl* mod_decl = nullptr;
            //const tir::Module* module = nullptr;
            struct Option {
                const tir::TypeVar* parent_type;
                size_t index;
                const tir::TypeVar* struct_type;
            };
            std::optional<Option> option;
        };

        // size_t index = 0;

        bool is_super() const { return id.name == "super"; }
        bool is_wildcard() const { return id.name == "*"; }

        Elem(const Loc& loc, Identifier&& id, PtrVector<Type>&& args)
            : loc(loc), id(std::move(id)), args(std::move(args))
        {}

        std::optional<Inferred> infer(TypeChecker& checker, tir::Builder&, size_t, const Path& path, Inferred*, std::optional<tir::NodeKind>) const;
        std::optional<Inferred> infer_poly_args(TypeChecker&, tir::Builder&, size_t, const Path&, const Inferred&, std::optional<FnCallInferenceContext>) const;
    };

    std::vector<Elem> elems;
    // use paths are allowed to have un-instantiated type params
    bool is_use_path_ = false;

    // Set during name-binding, corresponds to the declaration that
    // is associated with the _first_ element of the path.
    // The rest of the path is resolved during type-checking.
    ast::NamedDecl* start_decl = nullptr;
    std::shared_ptr<SymbolTable> symbol_table;

    // Set during type-checking
    bool is_value = false;
    // represents tuple-like enum options, or tuple-like structs
    bool is_ctor = false;

    Path(const Loc& loc, bool is_use_path, std::vector<Elem>&& elems)
        : Node(loc), is_use_path_(is_use_path), elems(std::move(elems))
    {}

    std::optional<Elem::Inferred> infer_path(TypeChecker&, tir::Builder&, std::optional<tir::NodeKind>, std::optional<FnCallInferenceContext> = std::nullopt) const;
    const tir::Var* infer(TypeChecker&, tir::Builder&, std::optional<tir::NodeKind>, std::optional<FnCallInferenceContext> = std::nullopt) const;

    const tir::TypeVar* infer_record_constructor(TypeChecker&, tir::Builder&);

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Filter --------------------------------------------------------------------------

/// A partial evaluation filter
struct Filter : public Node {
    Ptr<Expr> expr;

    mutable const tir::ValueVar* value = nullptr;

    Filter(const Loc& loc, Ptr<Expr>&& expr)
        : Node(loc), expr(std::move(expr))
    {}

    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*);
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Attributes ----------------------------------------------------------------------

/// Base class for all attributes.
struct Attr : public Node {
    std::string name;

    Attr(const Loc& loc, std::string&& name)
        : Node(loc), name(std::move(name))
    {}

    mutable bool checked = false;

    /// Checks that the attribute is well-formed.
    virtual void check(TypeChecker&, const ast::Node*) = 0;
    /// Finds the sub-attribute with the given name in this attribute.
    virtual const Attr* find(const std::string_view&) const;

    void bind(NameBinder&) override;
};

/// Attribute with an associated path.
struct PathAttr : public Attr {
    Path path;

    PathAttr(const Loc& loc, std::string&& name, Path&& path)
        : Attr(loc, std::move(name)), path(std::move(path))
    {}

    void check(TypeChecker&, const ast::Node*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Attribute with an associated literal.
struct LiteralAttr : public Attr {
    Literal lit;

    LiteralAttr(const Loc& loc, std::string&& name, const Literal& lit)
        : Attr(loc, std::move(name)), lit(lit)
    {}

    void check(TypeChecker&, const ast::Node*) override;
    void print(Printer&) const override;
};

/// Attribute with only a name, optionally followed by a list of attribute
/// arguments (e.g `export`, or `allow(max_errors = 5, unused_identifiers)`).
struct NamedAttr : public Attr {
    PtrVector<Attr> args;

    NamedAttr(const Loc& loc, std::string&& name, PtrVector<Attr>&& args)
        : Attr(loc, std::move(name)), args(std::move(args))
    {}

    const Attr* find(const std::string_view&) const override;

    void check(TypeChecker&, const ast::Node*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Attribute list for statement blocks, or function declarations.
struct AttrList : public NamedAttr {
    AttrList(const Loc& loc, PtrVector<Attr>&& attrs)
        : NamedAttr(loc, "", std::move(attrs))
    {}

    void check(TypeChecker&, const ast::Node*) override;
    void print(Printer&) const override;
};

// Types ---------------------------------------------------------------------------

/// Primitive type (integer, float, ...).
struct PrimType : public Type {
    enum Tag {
        Bool,
        I8,
        I16,
        I32,
        I64,
        U8,
        U16,
        U32,
        U64,
        F16,
        F32,
        F64,
        Error
    };

    Tag tag;

    PrimType(const Loc& loc, Tag tag)
        : Type(loc), tag(tag)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;

    static std::string tag_to_string(Tag tag);
    static Tag tag_from_token(const Token&);
};

/// Tuple type, made of a product of simpler types.
struct TupleType : public Type {
    PtrVector<Type> args;

    TupleType(const Loc& loc, PtrVector<Type>&& args)
        : Type(loc), args(std::move(args))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Base class for array types.
struct ArrayType : public Type {
    Ptr<Type> elem;

    ArrayType(const Loc& loc, Ptr<Type>&& elem)
        : Type(loc), elem(std::move(elem))
    {}

    void bind(NameBinder&) override;
};

/// Sized array type.
struct SizedArrayType : public ArrayType {
    std::variant<size_t, ast::Path> size;
    bool is_simd;

    SizedArrayType(const Loc& loc, Ptr<Type>&& elem, std::variant<size_t, ast::Path>&& size, bool is_simd)
        : ArrayType(loc, std::move(elem)), size(std::move(size)), is_simd(is_simd)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Unsized array type.
struct UnsizedArrayType : public ArrayType {
    UnsizedArrayType(const Loc& loc, Ptr<Type>&& elem)
        : ArrayType(loc, std::move(elem))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void print(Printer&) const override;
};

/// Function type, consisting of domain and codomain types.
struct FnType : public Type {
    Ptr<Type> from;
    Ptr<Type> to;

    FnType(const Loc& loc, Ptr<Type>&& from, Ptr<Type>&& to)
        : Type(loc), from(std::move(from)), to(std::move(to))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

struct PtrType : public Type {
    Ptr<Type> pointee;
    bool is_mut;
    size_t addr_space;

    PtrType(const Loc& loc, Ptr<Type>&& pointee, bool is_mut, size_t addr_space)
        : Type(loc), pointee(std::move(pointee)), is_mut(is_mut), addr_space(addr_space)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A type application.
struct TypeApp : public Type {
    Path path;

    TypeApp(const Loc& loc, Path&& path)
        : Type(loc), path(std::move(path))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// The codomain of functions that don't return anything.
struct NoCodomType : public Type {
    NoCodomType(const Loc& loc)
        : Type(loc)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Type resulting from a parsing error.
struct ErrorType : public Type {
    ErrorType(const Loc& loc)
        : Type(loc)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Statements ----------------------------------------------------------------------

/// Statement that introduces a new symbol in the scope, with an optional initializer.
struct LetStmt : public Stmt {
    Ptr<Ptrn> ptrn;
    Ptr<Expr> init;

    LetStmt(const Loc& loc, Ptr<Ptrn>&& ptrn, Ptr<Expr>&& init)
        : Stmt(loc), ptrn(std::move(ptrn)), init(std::move(init))
    {}

    bool is_jumping() const override;
    bool needs_semicolon() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Statement containing mutually recursive declarations.
struct RecDeclsStmt : public Stmt {
    PtrVector<Decl> decls;

    mutable tir::LetRecBuilder* builder = nullptr;
    // set during type-checking
    // ScopeBuilder* scope = nullptr;

    RecDeclsStmt(const Loc& loc, PtrVector<Decl>&& decls)
        : Stmt(loc), decls(std::move(decls))
    {}

    bool is_jumping() const override;
    bool needs_semicolon() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Statement evaluating an expression.
struct ExprStmt : public Stmt {
    Ptr<Expr> expr;

    ExprStmt(const Loc& loc, Ptr<Expr>&& expr)
        : Stmt(loc), expr(std::move(expr))
    {}

    bool is_jumping() const override;
    bool needs_semicolon() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Expressions ---------------------------------------------------------------------

/// Manually typed expression.
struct TypedExpr : public Expr {
    Ptr<Expr> expr;
    Ptr<Type> type;

    TypedExpr(const Loc& loc, Ptr<Expr>&& expr, Ptr<Type>&& type)
        : Expr(loc)
        , expr(std::move(expr))
        , type(std::move(type))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Expression made of a path to an identifier.
struct PathExpr : public Expr {
    Path path;

    PathExpr(Path&& path)
        : Expr(path.loc), path(std::move(path))
    {}

    bool is_constant() const override;
    void write_to() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Expression made of a literal.
struct LiteralExpr : public Expr {
    Literal lit;

    LiteralExpr(const Loc& loc, const Literal& lit)
        : Expr(loc), lit(lit)
    {}

    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Expression summoning an implicit value.
struct SummonExpr : public Expr {
    Ptr<Type> type_expr;

    const Expr* resolved = nullptr;

    SummonExpr(const Loc& loc, Ptr<Type>&& type_expr)
        : Expr(loc), type_expr(std::move(type_expr))
    {}

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Field expression, part of a record expression.
struct FieldExpr : public Expr {
    Identifier id;
    Ptr<Expr> expr;

    size_t index;

    FieldExpr(
        const Loc& loc,
        Identifier&& id,
        Ptr<Expr>&& expr)
        : Expr(loc)
        , id(std::move(id))
        , expr(std::move(expr))
    {}

    bool is_etc() const { return false; }

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Record-like braced expression containing fields
/// (e.g. `S { x = 1, y = 2 }` or `foo() .{ x = 1 }`).
struct RecordExpr : public Expr {
    std::optional<Path> path;
    Ptr<Expr> expr;
    PtrVector<FieldExpr> fields;

    // Set during type-checking if the record is an enumeration variant
    std::optional<size_t> variant_index = std::nullopt;

    /// Constructor for the record constructor form: `S { x = 1, y = 2 }`.
    RecordExpr(
        const Loc& loc,
        Path&& path,
        PtrVector<FieldExpr>&& fields)
        : Expr(loc)
        , path(std::move(path))
        , fields(std::move(fields))
    {}

    /// Constructor for the record modification form: `foo() .{ x = 1 }`.
    RecordExpr(
        const Loc& loc,
        Ptr<Expr>&& expr,
        PtrVector<FieldExpr>&& fields)
        : Expr(loc)
        , expr(std::move(expr))
        , fields(std::move(fields))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Expression enclosed by parenthesis and made of several expressions separated by commas.
struct TupleExpr : public Expr {
    PtrVector<Expr> args;

    TupleExpr(const Loc& loc, PtrVector<Expr>&& args)
        : Expr(loc), args(std::move(args))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Array expression.
struct ArrayExpr : public Expr {
    PtrVector<Expr> elems;
    bool is_simd;

    ArrayExpr(const Loc& loc, PtrVector<Expr>&& elems, bool is_simd)
        : Expr(loc), elems(std::move(elems)), is_simd(is_simd)
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Array expression repeating a given value a given number of times.
struct RepeatArrayExpr : public Expr {
    Ptr<Expr> elem;
    std::variant<size_t, ast::Path> size;
    bool is_simd;

    RepeatArrayExpr(const Loc& loc, Ptr<Expr>&& elem, std::variant<size_t, ast::Path>&& size, bool is_simd)
        : Expr(loc), elem(std::move(elem)), size(std::move(size)), is_simd(is_simd)
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

struct FnDecl;

/// Anonymous function expression.
struct FnExpr : public Expr {
    Ptr<Filter> filter;
    Ptr<Ptrn>   param;
    Ptr<Type>   ret_type;
    Ptr<Expr>   body;

    // set during name-binding, if this is actually part of a FnDecl.
    mutable FnDecl* decl = nullptr;

    // set during type-checking
    // mutable const tir::Value* tir_body = nullptr;
    mutable const tir::ValueVar* return_ = nullptr;
    mutable const tir::TypeVar* codom = nullptr;

    FnExpr(
        const Loc& loc,
        Ptr<Filter>&& filter,
        Ptr<Ptrn>&& param,
        Ptr<Type>&& ret_type,
        Ptr<Expr>&& body)
        : Expr(loc)
        , filter(std::move(filter))
        , param(std::move(param))
        , ret_type(std::move(ret_type))
        , body(std::move(body))
    {}

    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    const tir::Function* infer_function(TypeChecker&, tir::Builder&);
    const tir::Function* check_function(TypeChecker&, tir::Builder&, const tir::TypeVar*);
    void bind(NameBinder&, bool);
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Block of code, whose result is the last expression in the block.
struct BlockExpr : public Expr {
    PtrVector<Stmt> stmts;
    bool last_semi;

    BlockExpr(const Loc& loc, PtrVector<Stmt>&& stmts, bool last_semi)
        : Expr(loc), stmts(std::move(stmts)), last_semi(last_semi)
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Function or constructor call with a single expression (can be a tuple) for the arguments.
struct CallExpr : public Expr {
    Ptr<Expr> callee;
    Ptr<Expr> arg;

    CallExpr(const Loc& loc, Ptr<Expr>&& callee, Ptr<Expr>&& arg)
        : Expr(loc)
        , callee(std::move(callee))
        , arg(std::move(arg))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    void write_to() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Projection operator (.).
struct ProjExpr : public Expr {
    Ptr<Expr> expr;
    std::variant<Identifier, size_t> field;

    size_t index;

    /// Constructor for projection expressions of the form `x.y`
    ProjExpr(const Loc& loc, Ptr<Expr>&& expr, Identifier&& field)
        : Expr(loc)
        , expr(std::move(expr))
        , field(std::move(field))
    {}

    /// Constructor for projection expressions of the form `x.0`
    ProjExpr(const Loc& loc, Ptr<Expr>&& expr, size_t index)
        : Expr(loc)
        , expr(std::move(expr))
        , field(index)
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    void write_to() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// If/Else expression (the else branch is optional).
struct IfExpr : public Expr {
    Ptr<Ptrn> ptrn;
    Ptr<Expr> expr;
    Ptr<Expr> cond;
    Ptr<Expr> if_true;
    Ptr<Expr> if_false;

    // Constructor for the conditional form: `if cond { body }`
    IfExpr(
        const Loc& loc,
        Ptr<Expr>&& cond,
        Ptr<Expr>&& if_true,
        Ptr<Expr>&& if_false)
        : Expr(loc)
        , cond(std::move(cond))
        , if_true(std::move(if_true))
        , if_false(std::move(if_false))
    {}

    // Constructor for the pattern form: `if let ptrn = expr { body }`
    IfExpr(
            const Loc& loc,
            Ptr<Ptrn>&& ptrn,
            Ptr<Expr>&& expr,
            Ptr<Expr>&& if_true,
            Ptr<Expr>&& if_false)
            : Expr(loc)
            , ptrn(std::move(ptrn))
            , expr(std::move(expr))
            , if_true(std::move(if_true))
            , if_false(std::move(if_false))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Case within a match expression.
struct CaseExpr : public Expr {
    Ptr<Ptrn> ptrn;
    Ptr<Expr> expr;

    CaseExpr(const Loc& loc, Ptr<Ptrn>&& ptrn, Ptr<Expr>&& expr)
        : Expr(loc)
        , ptrn(std::move(ptrn))
        , expr(std::move(expr))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Match expression.
struct MatchExpr : public Expr {
    Ptr<Expr> arg;
    PtrVector<CaseExpr> cases;

    MatchExpr(const Loc& loc, Ptr<Expr>&& arg, PtrVector<CaseExpr>&& cases)
        : Expr(loc)
        , arg(std::move(arg))
        , cases(std::move(cases))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Base class for loop expressions (while, for)
struct LoopExpr : public Expr {
    // Set during IR emission
    mutable const tir::ValueVar* break_ = nullptr;
    mutable const tir::ValueVar* continue_ = nullptr;

    LoopExpr(const Loc& loc)
        : Expr(loc)
    {}
};

/// While loop expression.
struct WhileExpr : public LoopExpr {
    Ptr<Ptrn> ptrn;
    Ptr<Expr> expr;
    Ptr<Expr> cond;
    Ptr<Expr> body;

    // Constructor for the conditional form: `while cond { body }`
    WhileExpr(const Loc& loc, Ptr<Expr>&& cond, Ptr<Expr>&& body)
        : LoopExpr(loc), cond(std::move(cond)), body(std::move(body))
    {}

    // Constructor for the pattern form: `while let ptrn = expr { body }`
    WhileExpr(const Loc& loc, Ptr<Ptrn>&& ptrn, Ptr<Expr>&& expr, Ptr<Expr>&& body)
            : LoopExpr(loc), ptrn(std::move(ptrn)), expr(std::move(expr)), body(std::move(body))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// For loop expression.
struct ForExpr : public LoopExpr {
    Ptr<FnExpr> body;
    Ptr<Expr> generator;
    Ptr<Expr> generator_args;

    ForExpr(const Loc& loc, Ptr<FnExpr>&& body, Ptr<Expr>&& generator, Ptr<Expr>&& generator_args)
        : LoopExpr(loc), body(std::move(body)), generator(std::move(generator)), generator_args(std::move(generator_args))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Break expression.
struct BreakExpr : public Expr {
    const LoopExpr* loop = nullptr;

    BreakExpr(const Loc& loc)
        : Expr(loc)
    {}

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Break expression.
struct ContinueExpr : public Expr {
    const LoopExpr* loop = nullptr;

    ContinueExpr(const Loc& loc)
        : Expr(loc)
    {}

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Break expression.
struct ReturnExpr : public Expr {
    const FnExpr* fn = nullptr;

    ReturnExpr(const Loc& loc)
        : Expr(loc)
    {}

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Unary expression (negation, increment, ...).
struct UnaryExpr : public Expr {
    enum Tag {
        Not,
        Plus,
        Minus,
        AddrOf,
        AddrOfMut,
        Deref,
        PreInc,
        PostInc,
        PreDec,
        PostDec,
        Known,
        Forget,
        Error
    };
    Tag tag;
    Ptr<Expr> arg;

    UnaryExpr(const Loc& loc, Tag tag, Ptr<Expr>&& arg)
        : Expr(loc), tag(tag), arg(std::move(arg))
    {}

    bool is_prefix() const { return !is_postfix(); }
    bool is_postfix() const { return is_postfix(tag); }

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;

    bool is_inc() const { return is_inc(tag); }
    bool is_dec() const { return is_dec(tag); }

    static bool is_inc(Tag tag) { return tag == PreInc || tag == PostInc; }
    static bool is_dec(Tag tag) { return tag == PreDec || tag == PostDec; }
    static bool is_postfix(Tag tag) { return tag == PostInc || tag == PostDec; }

    static std::string tag_to_string(Tag);
    static Tag tag_from_token(const Token&, bool);
};

/// Binary expression (addition, logical operations, ...).
struct BinaryExpr : public Expr {
    enum Tag {
        Eq, AddEq, SubEq, MulEq, DivEq, RemEq,
        LShftEq, RShftEq,
        AndEq, OrEq, XorEq,
        Add, Sub, Mul, Div, Rem,
        LShft, RShft,
        And, Or, Xor,
        LogicAnd, LogicOr,
        CmpLT, CmpGT, CmpLE, CmpGE, CmpEq, CmpNE,
        Error
    };
    Tag tag;
    Ptr<Expr> left;
    Ptr<Expr> right;

    BinaryExpr(
        const Loc& loc,
        Tag tag,
        Ptr<Expr>&& left,
        Ptr<Expr>&& right)
        : Expr(loc), tag(tag), left(std::move(left)), right(std::move(right))
    {}

    bool has_eq() const { return has_eq(tag); }
    bool has_cmp() const { return has_cmp(tag); }
    bool is_logic() const { return is_logic(tag); }

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;
    int precedence() const { return precedence(tag); }

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::ExprBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;

    static Tag remove_eq(Tag);
    static bool has_eq(Tag);
    static bool has_cmp(Tag);
    static bool is_logic(Tag);

    static int precedence(Tag);
    static int max_precedence();

    static std::string tag_to_string(Tag);
    static Tag tag_from_token(const Token&);
};

/// Filter expression to force execution of calls.
struct FilterExpr : public Expr {
    Ptr<Filter> filter;
    Ptr<Expr> expr;

    FilterExpr(
        const Loc& loc,
        Ptr<ast::Filter>&& filter,
        Ptr<Expr>&& expr)
        : Expr(loc)
        , filter(std::move(filter))
        , expr(std::move(expr))
    {}

    bool has_side_effect() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Explicit cast using the `as` operator.
struct CastExpr : public Expr {
    Ptr<Expr> expr;
    Ptr<Type> type;

    CastExpr(
        const Loc& loc,
        Ptr<Expr>&& expr,
        Ptr<Type>&& type)
        : Expr(loc), expr(std::move(expr)), type(std::move(type))
    {}

    bool is_jumping() const override;
    bool has_side_effect() const override;
    bool is_constant() const override;

    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Inline assembly expression.
struct AsmExpr : public Expr {
    struct Constr {
        Loc loc;
        std::string name;
        Ptr<Expr> expr;

        Constr(const Loc& loc, std::string&& name, Ptr<Expr>&& expr)
            : loc(loc), name(std::move(name)), expr(std::move(expr))
        {}
    };

    std::string src;
    std::vector<Constr> ins, outs;
    std::vector<std::string> clobs, opts;

    AsmExpr(
        const Loc& loc,
        std::string&& src,
        std::vector<Constr>&& ins,
        std::vector<Constr>&& outs,
        std::vector<std::string>&& clobs,
        std::vector<std::string>&& opts)
        : Expr(loc)
        , src(std::move(src))
        , ins(std::move(ins))
        , outs(std::move(outs))
        , clobs(std::move(clobs))
        , opts(std::move(opts))
    {}

    bool has_side_effect() const override;

    
    const tir::Var* infer(TypeChecker&, tir::ExprBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Incorrect expression, as a result of parsing.
struct ErrorExpr : public Expr {
    ErrorExpr(const Loc& loc)
        : Expr(loc)
    {}

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Declarations --------------------------------------------------------------------

/// Declaration associated with an identifier.
struct NamedDecl : public Decl {
    Identifier id;

    mutable const tir::Key* key = nullptr;

    NamedDecl(const Loc& loc, Identifier&& id)
        : Decl(loc), id(std::move(id))
    {}
};

/// Value declaration associated with an identifier.
struct ValueDecl : public NamedDecl {
    ValueDecl(const Loc& loc, Identifier&& id)
        : NamedDecl(loc, std::move(id))
    {}
};

/// Datatype declaration with a constructor associated with an identifier.
struct CtorDecl : public NamedDecl {
    CtorDecl(const Loc& loc, Identifier&& id)
        : NamedDecl(loc, std::move(id))
    {}
};

/// Polymorphic definition parameter, introduced by the operator [].
struct PolyParam : public NamedDecl {
    PolyParam(const Loc& loc, Identifier&& id, bool implicit) : NamedDecl(loc, std::move(id)), implicit(implicit) {}

    virtual const tir::Var* build_param(TypeChecker&, PolyParamsInfer&) const = 0;

    bool implicit;
};

/// Type form of polymorphic parameters
/// Introduced by an identifier, optionally preceded by `type`
struct TypeParam : public PolyParam {
    TypeParam(const Loc& loc, Identifier&& id)
        : PolyParam(loc, std::move(id), false)
    {}

    // Set during type-checking. Contains the type variable
    mutable const tir::TypeVar* type = nullptr;

    const tir::Var* build_param(TypeChecker&, PolyParamsInfer&) const override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

struct ModParam : public PolyParam {
    ModParam(const Loc& loc, Identifier&& id, bool implicit, Path&& signature) : PolyParam(loc, std::move(id), implicit), signature(std::move(signature)) {}

    Path signature;

    // Set during type-checking. Contains the module variable
    mutable const tir::ModVar* module = nullptr;

    const tir::Var* build_param(TypeChecker&, PolyParamsInfer&) const override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Polymorphic parameter list, of the form [T, U, ...]
struct PolyParamList : public Node {
    PtrVector<PolyParam> params;

    PolyParamList(const Loc& loc, PtrVector<PolyParam>&& params)
        : Node(loc), params(std::move(params))
    {}

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Pattern binding associated with an identifier.
struct PtrnDecl : public ValueDecl {
    bool is_mut;

    // Set during type-checking.
    mutable bool written_to = false;

    PtrnDecl(const Loc& loc, Identifier&& id, bool is_mut = false)
        : ValueDecl(loc, std::move(id)), is_mut(is_mut)
    {}

    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*);
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Declaration that introduces an implicit value, or implicit value generator in the scope
struct ImplicitDecl : public Decl {
    Ptr<Type> type_annotation;
    Ptr<PolyParamList> poly_params;
    Ptr<Ptrn> dependencies;
    Ptr<Expr> body;

    ImplicitDecl(const Loc& loc,
                 Ptr<Type>&& type_annotation,
                 Ptr<PolyParamList>&& poly_params,
                 Ptr<Ptrn>&& dependencies,
                 Ptr<Expr>&& value)
            : Decl(loc)
            , type_annotation(std::move(type_annotation))
            , poly_params(std::move(poly_params))
            , dependencies(std::move(dependencies))
            , body(std::move(value))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/*struct ImplicitInstantiationExpr : public Expr {
    ImplicitDecl* impl;
    std::vector<const tir::Type*> type_args;
    Ptr<Expr> arg;

    ImplicitInstantiationExpr(ImplicitDecl* impl, std::vector<const tir::Type*>&& type_args, Ptr<Expr>&& arg) : Expr(impl->loc), impl(impl), type_args(std::move(type_args)), arg(std::move(arg)) {}

    const tir::Var* infer(TypeChecker&) override;
    void bind(NameBinder&) override {
        assert(false);
    };
    void print(Printer&) const override;
};*/

/// Static (top-level) declaration.
struct StaticDecl : public ValueDecl {
    Ptr<Type> type;
    Ptr<Expr> init;
    std::vector<StaticDecl*> others;

    bool is_mut;

    StaticDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<Type>&& type,
        Ptr<Expr>&& init,
        bool is_mut = false)
        : ValueDecl(loc, std::move(id))
        , type(std::move(type))
        , init(std::move(init))
        , is_mut(is_mut)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Function declaration.
struct FnDecl : public ValueDecl {
    Ptr<FnExpr> fn;
    Ptr<PolyParamList> poly_params;

    FnDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<FnExpr>&& fn,
        Ptr<PolyParamList>&& poly_params)
        : ValueDecl(loc, std::move(id))
        , fn(std::move(fn))
        , poly_params(std::move(poly_params))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*);
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

struct RecordDecl;

/// Structure field declaration.
struct FieldDecl : public NamedDecl {
    Ptr<Type> type;
    Ptr<Expr> init;

    FieldDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<Type>&& type,
        Ptr<Expr>&& init)
        : NamedDecl(loc, std::move(id))
        , type(std::move(type))
        , init(std::move(init))
    {}

    // Set during name-binding, points to parent StructDecl/OptionDfecl
    RecordDecl* parent = nullptr;

    // Set during type-checking. Contains the type this field declares
    mutable const tir::TypeVar* field_type = nullptr;
    mutable const tir::ValueVar* default_value_fn = nullptr;

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Base class for declarations holding fields.
struct RecordDecl : public CtorDecl {
    PtrVector<FieldDecl> fields;

    RecordDecl(
        const Loc& loc,
        Identifier&& id,
        PtrVector<FieldDecl>&& fields)
        : CtorDecl(loc, std::move(id))
        , fields(std::move(fields))
    {}

};

/// Structure type declarations.
struct StructDecl : public RecordDecl {
    Ptr<PolyParamList> poly_params;
    bool is_tuple_like;

    StructDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<PolyParamList>&& poly_params,
        PtrVector<FieldDecl>&& fields,
        bool is_tuple_like)
        : RecordDecl(loc, std::move(id), std::move(fields))
        , poly_params(std::move(poly_params))
        , is_tuple_like(is_tuple_like)
    {}

    mutable const tir::Var* ctor_or_default_value_ = nullptr;
    const tir::Var* ctor_or_default_value(TypeChecker&) const;

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

struct EnumDecl;

/// Enumeration option declaration.
struct OptionDecl : public RecordDecl {
    Ptr<Type> param;
    bool has_fields;

    // Set during type-checking. Contains the type the option constructs
    mutable const tir::Var* maybe_ctor_type_or_unit = nullptr;

    // Set during type-checking for options that have braces
    // Note: can be a type constructor for a structure type
    const tir::Var* struct_type = nullptr;

    // Set at name-binding time, points to the parent enumeration
    EnumDecl* parent = nullptr;
    size_t index = -1;

    OptionDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<Type>&& param,
        PtrVector<FieldDecl>&& fields,
        bool has_fields)
        : RecordDecl(loc, std::move(id), std::move(fields))
        , param(std::move(param))
        , has_fields(has_fields)
    {}

    mutable const tir::Var* ctor_or_default_value_ = nullptr;
    const tir::Var* ctor_or_default_value(TypeChecker&) const;

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&, std::unique_ptr<PolyParamsInfer>&);
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Enumeration declaration.
struct EnumDecl : public CtorDecl {
    Ptr<PolyParamList> poly_params;
    PtrVector<OptionDecl> options;

    EnumDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<PolyParamList>&& poly_params,
        PtrVector<OptionDecl>&& options)
        : CtorDecl(loc, std::move(id))
        , poly_params(std::move(poly_params))
        , options(std::move(options))
    {}

    std::optional<OptionDecl*> find_member(const std::string_view&) const;

    // const tir::Type* unnamed_type;
    // std::unique_ptr<PolyParamsInfer> poly_params_infer;

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Type alias declaration.
struct TypeDecl : public NamedDecl {
    Ptr<PolyParamList> poly_params;
    Ptr<Type> aliased_type;

    TypeDecl(
        const Loc& loc,
        Identifier&& id,
        Ptr<PolyParamList>&& poly_params,
        Ptr<Type>&& aliased_type)
        : NamedDecl(loc, std::move(id))
        , poly_params(std::move(poly_params))
        , aliased_type(std::move(aliased_type))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

struct Signature : public Node {
    bool is_impl;
    Path path;

    Signature(const Loc& loc, bool is_impl, Path&& path)
        : Node(loc), is_impl(is_impl), path(std::move(path))
    {}

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// List of signatures implemented by a module
struct SignaturesList : public Node {
    PtrVector<Signature> signatures;

    SignaturesList(const Loc& loc, PtrVector<Signature>&& signatures)
        : Node(loc), signatures(std::move(signatures))
    {}

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Module definition.
struct ModDecl : public NamedDecl {
    bool is_sig;
    Ptr<PolyParamList> poly_params;
    PtrVector<Decl> decls;
    Ptr<SignaturesList> implements;
    ModDecl* super = nullptr;

    // Created in infer_head
    mutable const tir::Var* head = nullptr;
    std::unique_ptr<PolyParamsInfer>* poly_params_infer_ptr = nullptr;
    std::vector<std::tuple<bool, const tir::SigVar*>> implemented_signatures;

    mutable const tir::SigVar* sig_var = nullptr;
    mutable const tir::ModVar* mod_var = nullptr;
    mutable tir::LetRecBuilder* infer_decls_in_this_builder = nullptr;
    mutable tir::LetRecBuilder* build_body_there = nullptr;

    mutable tir::AbstractBuilder* signature_incomplete_module_abs = nullptr;
    mutable tir::LetRecBuilder* signature_incomplete_module_letrec = nullptr;

    std::unordered_map<const tir::Key*, const tir::Var*> undefined_sig_members;

    /// Constructor for the implicitly defined global module.
    /// When using this constructor, the user is responsible for calling
    /// `set_super()` once the declarations have been added to the module.
    explicit ModDecl()
        : NamedDecl(Loc(), Identifier()), is_sig(false)
    {}

    /// Constructor for a regular module declaration.
    ModDecl(const Loc& loc, bool is_sig, Identifier&& id, Ptr<PolyParamList>&& poly_params, PtrVector<Decl>&& decls, Ptr<SignaturesList>&& implements)
        : NamedDecl(loc, std::move(id)), is_sig(is_sig), poly_params(std::move(poly_params)), decls(std::move(decls)), implements(std::move(implements))
    {
        set_super();
    }

    void set_super();
    std::optional<NamedDecl*> find_member(const std::string_view& name) const;

    const tir::Var* infer_head(TypeChecker&, tir::LetRecBuilder&);
    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// Module use, with or without `as`.
struct UseDecl : public NamedDecl {
    Path path;

    UseDecl(const Loc& loc, Path&& path, Identifier&& id)
        : NamedDecl(loc, std::move(id)), path(std::move(path))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind_head(NameBinder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;

    /// If true, don't consider this an actual declaration in the module
    bool is_alias() const {
        return id.name.empty();
    }

    PtrVector<UseDecl> wildcard_imports;
};

/// Incorrect declaration, coming from parsing.
struct ErrorDecl : public Decl {
    ErrorDecl(const Loc& loc) : Decl(loc) {}

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

// Patterns ------------------------------------------------------------------------

/// A pattern with a type assigned (e.g. `x : i32`).
struct TypedPtrn : public Ptrn {
    Ptr<Ptrn> ptrn;
    Ptr<Type> type;

    TypedPtrn(const Loc& loc, Ptr<Ptrn>&& ptrn, Ptr<Type>&& type)
        : Ptrn(loc), ptrn(std::move(ptrn)), type(std::move(type))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    const Expr* to_expr(Arena&) override;
    void print(Printer&) const override;
};

/// An identifier used as a pattern.
struct IdPtrn : public Ptrn {
    Ptr<PtrnDecl> decl;
    Ptr<Ptrn> sub_ptrn;

    IdPtrn(const Loc& loc, Ptr<PtrnDecl>&& decl, Ptr<Ptrn>&& sub_ptrn)
        : Ptrn(loc), decl(std::move(decl)), sub_ptrn(std::move(sub_ptrn))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    const Expr* to_expr(Arena&) override;
    void print(Printer&) const override;
};

/// A literal used as a pattern.
struct LiteralPtrn : public Ptrn {
    Literal lit;

    LiteralPtrn(const Loc& loc, const Literal& lit)
        : Ptrn(loc), lit(lit)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    const Expr* to_expr(Arena&) override;
    void print(Printer&) const override;
};

struct ImplicitParamPtrn : public Ptrn {
    Ptr<Ptrn> underlying;

    ImplicitParamPtrn(const Loc& loc, Ptr<Ptrn>&& underlying)
        : Ptrn(loc), underlying(std::move(underlying))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A pattern that matches against a structure field.
struct FieldPtrn : public Ptrn {
    Identifier id;
    Ptr<Ptrn> ptrn;

    size_t index;

    FieldPtrn(const Loc& loc, Identifier&& id, Ptr<Ptrn>&& ptrn)
        : Ptrn(loc), id(std::move(id)), ptrn(std::move(ptrn))
    {}

    bool is_etc() const { return !ptrn; }

    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A pattern that matches against record-like types with named fields.
struct RecordPtrn : public Ptrn {
    Path path;
    PtrVector<FieldPtrn> fields;

    // Set during type-checking if the record is an enumeration variant
    std::optional<size_t> variant_index = std::nullopt;

    RecordPtrn(const Loc& loc, Path&& path, PtrVector<FieldPtrn>&& fields)
        : Ptrn(loc), path(std::move(path)), fields(std::move(fields))
    {}

    bool has_etc() const { return !fields.empty() && fields.back()->is_etc(); }

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A pattern that matches against constructor invocations.
struct CtorPtrn : public Ptrn {
    Path path;
    Ptr<Ptrn> arg;

    // Set during type-checking if the constructor is an enumeration variant
    std::optional<size_t> variant_index = std::nullopt;

    CtorPtrn(const Loc& loc, Path&& path, Ptr<Ptrn>&& arg)
        : Ptrn(loc), path(std::move(path)), arg(std::move(arg))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A pattern that matches against tuples.
struct TuplePtrn : public Ptrn {
    PtrVector<Ptrn> args;

    TuplePtrn(const Loc& loc, PtrVector<Ptrn>&& args)
        : Ptrn(loc), args(std::move(args))
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A pattern that matches arrays of fixed size.
struct ArrayPtrn : public Ptrn {
    PtrVector<Ptrn> elems;
    bool is_simd;

    ArrayPtrn(const Loc& loc, PtrVector<Ptrn>&& elems, bool is_simd)
        : Ptrn(loc), elems(std::move(elems)), is_simd(is_simd)
    {}

    const tir::Var* infer(TypeChecker&, tir::LetRecBuilder&) override;
    const tir::Var* check(TypeChecker&, tir::LetRecBuilder&, const tir::TypeVar*) override;
    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

/// A pattern resulting from a parsing error.
struct ErrorPtrn : public Ptrn {
    ErrorPtrn(const Loc& loc) : Ptrn(loc) {}

    void bind(NameBinder&) override;
    void print(Printer&) const override;
};

} // namespace ast

} // namespace artic

#endif // ARTIC_AST_H
