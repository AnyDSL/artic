#include "artic/emit.h"
#include "artic/lexer.h"
#include "artic/parser.h"
#include "artic/bind.h"
#include "artic/check.h"
#include "artic/locator.h"
#include "artic/print.h"
#include "artic/tir/print.h"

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

static std::shared_ptr<std::string> tabs_to_spaces(const std::string& str, size_t indent) {
    std::shared_ptr<std::string> res = std::make_shared<std::string>(std::string());
    res->reserve(str.size());
    for (auto c : str) {
        size_t n = 1;
        if (c == '\t')
            n = indent, c = ' ';
        res->append(n, c);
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

bool parse_file(Log& log, ::Arena& arena, ast::ModDecl& dst, const ParserOptions& options, std::unordered_set<std::filesystem::path>& seen, ModFile file) {
    // Tabs to spaces conversion is necessary in order to provide good error diagnostics.
    auto data = read_file(file.file_path);
    if (!data) {
        log::error("cannot open file '{}'", file.file_path);
        return false;
    }
    auto file_data = tabs_to_spaces(*data, options.tab_width);

    if (log.locator)
        log.locator->register_file(file.file_path, file_data);
    MemBuf mem_buf(*file_data);
    std::istream is(&mem_buf);

    Lexer lexer(log, file.file_path, is);
    Parser parser(log, lexer, arena, options, seen, file);
    parser.warns_as_errors = options.warns_as_errors;
    parser.parse(dst);
    return log.errors == 0;
}

std::tuple<Ptr<ast::ModDecl>, std::unique_ptr<Root>, bool> compile(
    const std::vector<std::string>& file_names,
    std::optional<std::filesystem::path> core_library_path,
    size_t tab_width,
    bool warns_as_errors,
    bool enable_all_warns,
    bool print_unspecialized,
    ::Arena& ast_arena,
    thorin::World& world,
    Log& log)
{
    auto program = ast_arena.make_ptr<ast::ModDecl>();
    ParserOptions parser_options = {
        .tab_width = tab_width,
        .warns_as_errors = warns_as_errors,
    };
    std::unordered_set<std::filesystem::path> seen;
    if (core_library_path) {
        Loc loc;
        ast::Identifier id(loc, "core");
        auto [core_mod, ok] = include_module(log, ast_arena, loc, parser_options, seen, *core_library_path, std::move(id));
        if (ok) {
            core_mod->hidden = true;
            program->decls.emplace_back(std::move(core_mod));
        } else
            return std::make_tuple(std::move(program), nullptr, false);
    }

    for (size_t i = 0, n = file_names.size(); i < n; ++i) {
        ModFile file {
            .file_path = file_names[i],
        };
        file.module_path = file.file_path.parent_path();
        if (!parse_file(log, ast_arena, *program, parser_options, seen, file))
            return std::make_tuple(std::move(program), nullptr, false);
    }

    program->set_super();

    CoreDeclarations core_declarations;
    NameBinder name_binder(log, ast_arena, core_declarations);
    name_binder.warns_as_errors = warns_as_errors;
    if (enable_all_warns)
        name_binder.warn_on_shadowing = true;

    TypeChecker type_checker(log, ast_arena, core_declarations);
    type_checker.warns_as_errors = warns_as_errors;

    if (!name_binder.run(*program))
        return std::make_tuple(std::move(program), nullptr, false);

    std::unique_ptr<Root> root_module = type_checker.run(*program);
    if (!root_module)
        return std::make_tuple(std::move(program), nullptr, false);

    if (!lower_match(root_module, log))
        return std::make_tuple(std::move(program), nullptr, false);

    if (print_unspecialized) {
        if (log.errors > 0 || log.warns > 0)
            log::out << '\n';
        artic::Printer p(log::out);
        p.tab = std::string(4, ' ');
        tir::Printer tp(p);
        tp.print(*root_module);
        log::out << '\n';
        log::out.stream.flush();
    }

    if (!lower_app(root_module))
        return std::make_tuple(std::move(program), nullptr, false);

    if (!lower_reflection(root_module))
        return std::make_tuple(std::move(program), nullptr, false);

    Emitter emitter(log, world, ast_arena);
    emitter.warns_as_errors = warns_as_errors;
    if (!emitter.run(*root_module))
        return std::make_tuple(std::move(program), std::move(root_module), false);
    return std::make_tuple(std::move(program), std::move(root_module), true);
}

std::optional<std::filesystem::path> find_core_library_location() {
    auto path = std::filesystem::current_path();
    while (path != path.parent_path()) {
        if (std::filesystem::is_directory(path)) {
            auto potential_library_path = path / std::filesystem::path("library");
            if (std::filesystem::exists(potential_library_path) && std::filesystem::is_directory(potential_library_path)) {
                return potential_library_path;
            }
        }
        path = path.parent_path();
    }
    return std::nullopt;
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
    ::Arena arena;
    return get<2>(artic::compile(file_names, find_core_library_location(), 4, false, false, false, arena, world, log));
}
