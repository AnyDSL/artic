#include "artic/emit.h"
#include "artic/lexer.h"
#include "artic/parser.h"
#include "artic/bind.h"
#include "artic/check.h"
#include "artic/summoner.h"
#include "artic/locator.h"

namespace artic {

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

std::tuple<Ptr<ast::ModDecl>, bool> compile(
    const std::vector<std::string>& file_names,
    const std::vector<std::string>& file_data,
    bool warns_as_errors,
    bool enable_all_warns,
    Arena& arena,
    TypeTable& type_table,
    thorin::World& world,
    Log& log)
{
    assert(file_data.size() == file_names.size());
    auto program = arena.make_ptr<ast::ModDecl>();
    for (size_t i = 0, n = file_names.size(); i < n; ++i) {
        if (log.locator)
            log.locator->register_file(file_names[i], file_data[i]);
        MemBuf mem_buf(file_data[i]);
        std::istream is(&mem_buf);

        Lexer lexer(log, file_names[i], is);
        Parser parser(log, lexer, arena);
        parser.warns_as_errors = warns_as_errors;
        auto module = parser.parse();
        if (log.errors > 0)
            return std::make_tuple(std::move(program), false);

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
    const std::vector<std::string>& file_data,
    thorin::World& world,
    std::ostream& error_stream)
{
    using namespace artic;
    Locator locator;
    log::Output out(error_stream, false);
    Log log(out, &locator);
    Arena arena;
    TypeTable type_table;
    return get<1>(artic::compile(file_names, file_data, false, false, arena, type_table, world, log));
}
