#ifndef ARTIC_PARSER_H
#define ARTIC_PARSER_H

#include <utility>
#include <algorithm>
#include <iterator>
#include <array>
#include <optional>
#include <string>

#include "artic/log.h"
#include "artic/lexer.h"
#include "artic/ast.h"

namespace artic {

/// Generates an AST from a stream of tokens.
class Parser : public Logger {
public:
    Parser(Log& log, Lexer&, Arena&);

    /// Parses a program read from the Lexer object.
    /// Errors are reported by the Logger.
    Ptr<ast::ModDecl> parse();

private:
    Ptr<ast::Decl>          parse_decl(bool = false);
    Ptr<ast::LetDecl>       parse_let_decl();
    Ptr<ast::FnDecl>        parse_fn_decl();
    Ptr<ast::FieldDecl>     parse_field_decl(bool);
    Ptr<ast::StructDecl>    parse_struct_decl();
    Ptr<ast::OptionDecl>    parse_option_decl();
    Ptr<ast::EnumDecl>      parse_enum_decl();
    Ptr<ast::ImplicitDecl>  parse_implicit_decl();
    Ptr<ast::StaticDecl>    parse_static_decl();
    Ptr<ast::TypeDecl>      parse_type_decl();
    Ptr<ast::ExtTypeDecl>   parse_ext_type_decl();
    Ptr<ast::TypeParam>     parse_type_param();
    Ptr<ast::TypeParamList> parse_type_params();
    Ptr<ast::ModDecl>       parse_mod_decl();
    Ptr<ast::UseDecl>       parse_use_decl();
    Ptr<ast::ErrorDecl>     parse_error_decl();

    /// Whether `tag` can begin a declaration, and is therefore a safe place to resume
    /// parsing after one has gone wrong.
    static bool begins_decl(Token::Tag);
    /// Skips tokens until the next declaration can be parsed. Braces are counted so a
    /// declaration nested in the body being skipped does not end the skip early.
    void skip_to_decl();

    Ptr<ast::Ptrn>          parse_ptrn(bool = false, bool = false);
    Ptr<ast::Ptrn>          parse_typed_ptrn(Ptr<ast::Ptrn>&&);
    Ptr<ast::IdPtrn>        parse_id_ptrn(ast::Identifier&&, bool);
    Ptr<ast::LiteralPtrn>   parse_literal_ptrn();
    Ptr<ast::FieldPtrn>     parse_field_ptrn();
    Ptr<ast::RecordPtrn>    parse_record_ptrn(ast::Path &&path);
    Ptr<ast::CtorPtrn>      parse_ctor_ptrn(ast::Path&& path);
    Ptr<ast::Ptrn>          parse_tuple_ptrn(bool = false, bool = false, Token::Tag = Token::LParen, Token::Tag = Token::RParen);
    Ptr<ast::ArrayPtrn>     parse_array_ptrn();
    Ptr<ast::ErrorPtrn>     parse_error_ptrn();

    Ptr<ast::Stmt>          parse_stmt();
    Ptr<ast::DeclStmt>      parse_decl_stmt();
    Ptr<ast::ExprStmt>      parse_expr_stmt();

    Ptr<ast::Expr>          parse_expr(bool = true);
    Ptr<ast::Expr>          parse_typed_expr(Ptr<ast::Expr>&&);
    Ptr<ast::PathExpr>      parse_path_expr();
    Ptr<ast::LiteralExpr>   parse_literal_expr();
    Ptr<ast::SummonExpr>    parse_summon_expr();
    Ptr<ast::FieldExpr>     parse_field_expr();
    Ptr<ast::RecordExpr>    parse_record_expr(ast::Path &&path);
    Ptr<ast::RecordExpr>    parse_record_expr(Ptr<ast::Expr> &&expr);
    Ptr<ast::Expr>          parse_tuple_expr();
    Ptr<ast::Expr>          parse_array_expr();
    Ptr<ast::BlockExpr>     parse_block_expr();
    Ptr<ast::FnExpr>        parse_fn_expr(Ptr<ast::Filter>&&, bool);
    Ptr<ast::CallExpr>      parse_call_expr(Ptr<ast::Expr>&&);
    Ptr<ast::ProjExpr>      parse_proj_expr(Ptr<ast::Expr>&&);
    Ptr<ast::IfExpr>        parse_if_expr();
    Ptr<ast::CaseExpr>      parse_case_expr();
    Ptr<ast::MatchExpr>     parse_match_expr();
    Ptr<ast::WhileExpr>     parse_while_expr();
    Ptr<ast::Expr>          parse_for_expr();
    Ptr<ast::BreakExpr>     parse_break_expr();
    Ptr<ast::ContinueExpr>  parse_continue_expr();
    Ptr<ast::ReturnExpr>    parse_return_expr();
    Ptr<ast::Expr>          parse_primary_expr(bool, bool = true);
    Ptr<ast::UnaryExpr>     parse_prefix_expr(bool);
    Ptr<ast::UnaryExpr>     parse_postfix_expr(Ptr<ast::Expr>&&);
    Ptr<ast::Expr>          parse_binary_expr(bool, int);
    Ptr<ast::Expr>          parse_filter_expr(Ptr<ast::Filter>&&);
    Ptr<ast::CastExpr>      parse_cast_expr(Ptr<ast::Expr>&&);
    Ptr<ast::AsmExpr>       parse_asm_expr();
    Ptr<ast::ErrorExpr>     parse_error_expr();

    Ptr<ast::Type>          parse_type();
    Ptr<ast::Type>          parse_named_type();
    Ptr<ast::PrimType>      parse_prim_type(ast::PrimType::Tag);
    Ptr<ast::Type>          parse_tuple_type();
    Ptr<ast::ArrayType>     parse_array_type();
    Ptr<ast::FnType>        parse_fn_type();
    Ptr<ast::PtrType>       parse_ptr_type();
    Ptr<ast::TypeApp>       parse_type_app();
    Ptr<ast::ErrorType>     parse_error_type();

    Ptr<ast::Filter>        parse_filter();

    Ptr<ast::AttrList>      parse_attr_list();
    Ptr<ast::Attr>          parse_attr();

    ast::Path               parse_path(ast::Identifier&&, bool);
    ast::Path               parse_path(bool allow_types = true) { return parse_path(parse_path_elem(), allow_types); }
    ast::Identifier         parse_path_elem();
    ast::Identifier         parse_id();
    ast::AsmExpr::Constr    parse_constr();
    Literal                 parse_lit();
    std::string             parse_str();
    size_t                  parse_addr_space();

    std::optional<std::variant<size_t, ast::Path>>   parse_array_size();

    std::pair<Ptr<ast::Expr>, Ptr<ast::Expr>> parse_cond_and_block();

    struct Tracker {
        const Parser* parser;
        Loc::Pos begin;

        Loc operator () () const {
            return Loc(parser->prev_.file, begin, parser->prev_.end);
        }

        Tracker(const Parser* parser, const Loc& loc)
            : parser(parser)
            , begin(loc.begin)
        {}

        Tracker(const Parser* parser)
            : Tracker(parser, parser->ahead().loc())
        {}
    };

    template <typename F, size_t N, size_t M>
    size_t parse_list(std::array<Token::Tag, N> ends, std::array<Token::Tag, M> seps, F f) {
        while (std::find(ends.begin(), ends.end(), ahead().tag()) == ends.end()) {
            f();
            auto sep_it = std::find(seps.begin(), seps.end(), ahead().tag());
            if (sep_it == seps.end()) break;
            eat(*sep_it);
        }
        return expect(ends);
    }

    template <typename F>
    void parse_list(Token::Tag end, Token::Tag sep, F f) {
        parse_list(std::array<Token::Tag, 1>{end}, std::array<Token::Tag, 1>{sep}, f);
    }

    /// Whether a parse error has already been reported about the token at `loc`. The
    /// recovery path re-reports whatever `expect()` has just complained about, and two
    /// messages on the same token say nothing the first one did not.
    bool reported_at(const Loc& loc) {
        if (last_error_.row == loc.begin.row && last_error_.col == loc.begin.col)
            return true;
        last_error_ = loc.begin;
        return false;
    }

    template <size_t N>
    size_t expect(std::array<Token::Tag, N> tags) {
        if (N == 1) {
            return expect(tags.front()) ? 0 : 1;
        } else {
            auto it = std::find(tags.begin(), tags.end(), ahead().tag());
            if (it == tags.end()) {
                std::string tag_list;
                for (size_t i = 0; i < N; i++) {
                    tag_list += '\'' + Token::tag_to_string(tags[i]) + '\'';
                    if (i != N - 1) tag_list += " or ";
                }
                if (!reported_at(ahead().loc()))
                    error(ahead().loc(), "expected {}, got '{}'", tag_list, ahead().string());
            } else
                next();
            return std::distance(it, tags.begin());
        }
    }

    /// Consumes `tag`, or reports it missing. A token that is *not* what was expected is
    /// left in place: it is usually the one that resynchronises the parse -- typically the
    /// `fn` opening the next declaration -- and eating it turns one mistake into an error
    /// per token until the end of the file.
    bool expect(Token::Tag tag) {
        if (ahead().tag() == tag) {
            next();
            return true;
        }
        if (!reported_at(ahead().loc()))
            error(ahead().loc(), "expected '{}', got '{}'",
                Token::tag_to_string(tag),
                ahead().string());
        return false;
    }

    void eat(Token::Tag tag) {
        assert(ahead().tag() == tag);(void)tag;
        next();
    }

    bool accept(Token::Tag tag) {
        if (ahead().tag() == tag) {
            eat(tag);
            return true;
        }
        return false;
    }

    void next() {
        prev_ = ahead_[0].loc();
        for (int i = 0; i < max_ahead - 1; i++)
            ahead_[i] = ahead_[i + 1];
        ahead_[max_ahead - 1] = lexer_.next();
    }

    const Token& ahead(int i = 0) const {
        assert(i < max_ahead);
        return ahead_[i];
    }

    static constexpr int max_ahead = 3;

    Token ahead_[max_ahead];
    Lexer& lexer_;
    Loc prev_;
    Loc::Pos last_error_ = { -1, -1 };
    Arena& _arena;
};

} // namespace artic

#endif // ARTIC_PARSER_H
