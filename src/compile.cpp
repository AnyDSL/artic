#include "artic/emit.h"
#include "artic/lexer.h"
#include "artic/parser.h"
#include "artic/bind.h"
#include "artic/check.h"
#include "artic/summoner.h"
#include "artic/locator.h"

namespace artic {

static std::optional<std::string> read_file(const std::filesystem::path& file) {
    std::ifstream is(file);
    if (!is)
        return std::nullopt;
    // Try/catch needed in case file is a directory (throws exception upon read)
    try {
        return std::make_optional(std::string(
            std::istreambuf_iterator<char>(is),
            std::istreambuf_iterator<char>()
        ));
    } catch (...) {
        return std::nullopt;
    }
}

static std::string tabs_to_spaces(const std::string& str, size_t indent) {
    std::string res;
    res.reserve(str.size());
    for (auto c : str) {
        size_t n = 1;
        if (c == '\t')
            n = indent, c = ' ';
        res.append(n, c);
    }
    return res;
}

// A read-only buffer from memory, not performing any copy.
struct MemBuf : public std::streambuf {
    MemBuf(const std::string& str) {
        setg(
            const_cast<char*>(str.data()),
            const_cast<char*>(str.data()),
            const_cast<char*>(str.data() + str.size()));
    }

    std::streampos seekoff(std::streamoff off, std::ios_base::seekdir way, std::ios_base::openmode) override {
        if (way == std::ios_base::beg)
            setg(eback(), eback() + off, egptr());
        else if (way == std::ios_base::cur)
            setg(eback(), gptr() + off, egptr());
        else if (way == std::ios_base::end)
            setg(eback(), egptr() + off, egptr());
        else
            return std::streampos(-1);
        return gptr() - eback();
    }

    std::streampos seekpos(std::streampos pos, std::ios_base::openmode mode) override {
        return seekoff(std::streamoff(pos), std::ios_base::beg, mode);
    }

    std::streamsize showmanyc() override {
        return egptr() - gptr();
    }
};

std::tuple<Ptr<ast::ModDecl>, bool> parse_file(Log& log, Arena& arena, std::filesystem::path path, const ParserOptions& options) {
    // Tabs to spaces conversion is necessary in order to provide good error diagnostics.
    auto data = read_file(path);
    if (!data) {
        log::error("cannot open file '{}'", path);
        return { nullptr, false };
    }
    auto file_data = tabs_to_spaces(*data, options.tab_width);

    if (log.locator)
        log.locator->register_file(path, file_data);
    MemBuf mem_buf(file_data);
    std::istream is(&mem_buf);

    Lexer lexer(log, path, is);
    Parser parser(log, lexer, arena);
    parser.warns_as_errors = options.warns_as_errors;
    auto module = parser.parse();
    return std::make_tuple(std::move(module), log.errors == 0);
}

std::tuple<Ptr<ast::ModDecl>, bool> compile(
    const std::vector<std::string>& file_names,
    size_t tab_width,
    bool warns_as_errors,
    bool enable_all_warns,
    Arena& arena,
    thorin::World& world,
    Log& log)
{
    auto program = arena.make_ptr<ast::ModDecl>();
    ParserOptions parser_options = {
        .tab_width = tab_width,
        .warns_as_errors = warns_as_errors,
    };
    for (size_t i = 0, n = file_names.size(); i < n; ++i) {
        auto [module, no_errors] = parse_file(log, arena, file_names[i], parser_options);
        if (!no_errors)
            return std::make_tuple(std::move(program), false);
        assert(module);
        program->decls.insert(
            program->decls.end(),
            std::make_move_iterator(module->decls.begin()),
            std::make_move_iterator(module->decls.end())
        );
    }

    program->set_super();

    NameBinder name_binder(log, arena);
    name_binder.warns_as_errors = warns_as_errors;
    if (enable_all_warns)
        name_binder.warn_on_shadowing = true;

    TypeTable type_table;
    TypeChecker type_checker(log, type_table, arena);
    type_checker.warns_as_errors = warns_as_errors;

    Summoner summoner(log, arena);

    if (!name_binder.run(*program) || !type_checker.run(*program) || !summoner.run(*program))
        return std::make_tuple(std::move(program), false);

    Emitter emitter(log, world, arena);
    emitter.warns_as_errors = warns_as_errors;
    if (!emitter.run(*program))
        return std::make_tuple(std::move(program), false);
    return std::make_tuple(std::move(program), true);
}

} // namespace artic

/// Entry-point for the JIT in the runtime system
bool compile(
    const std::vector<std::string>& file_names,
    /* no longer used */ const std::vector<std::string>& file_data,
    thorin::World& world,
    std::ostream& error_stream)
{
    using namespace artic;
    Locator locator;
    log::Output out(error_stream, false);
    Log log(out, &locator);
    Arena arena;
    return get<1>(artic::compile(file_names, 4, false, false, arena, world, log));
}
