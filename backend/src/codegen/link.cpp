#include <clang/Basic/Diagnostic.h>
#include <clang/Basic/DiagnosticOptions.h>
#include <clang/CodeGen/CodeGenAction.h>
#include <clang/Driver/Compilation.h>
#include <clang/Driver/Driver.h>
#include <clang/Frontend/CompilerInstance.h>
#include <clang/Frontend/CompilerInvocation.h>
#include <clang/Frontend/TextDiagnosticPrinter.h>
#include <codegen/link.h>
#include <codegen/module.h>
#include <codegen/output.h>
#include <cstdlib>
#include <cuda_launch_source.h>
#include <lld/Common/CommonLinkerContext.h>
#include <lld/Common/Driver.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/Support/Path.h>
#include <llvm/TargetParser/Triple.h>
#include <stdexcept>

#ifdef LLD_HAS_DRIVER
LLD_HAS_DRIVER(elf)
#endif

namespace {

    class ClangJobs {
        std::string                                        diagnosticsText;
        llvm::raw_string_ostream                           diagnosticsStream{diagnosticsText};
        llvm::IntrusiveRefCntPtr<clang::DiagnosticOptions> diagnosticOptions{new clang::DiagnosticOptions};
        clang::TextDiagnosticPrinter                       printer{diagnosticsStream, diagnosticOptions.get()};
        clang::DiagnosticsEngine diagnostics{new clang::DiagnosticIDs, diagnosticOptions, &printer, false};
        clang::driver::Driver    driver;

      public:
        explicit ClangJobs(llvm::StringRef triple) : driver(BLINK_CLANG_EXECUTABLE, triple, diagnostics) {}

        std::unique_ptr<clang::driver::Compilation> plan(llvm::ArrayRef<const char*> args) {
            llvm::SmallVector<const char*, 16> argv{BLINK_CLANG_EXECUTABLE};
            argv.append(args.begin(), args.end());
            std::unique_ptr<clang::driver::Compilation> compilation(driver.BuildCompilation(argv));
            if (!compilation || compilation->containsError() || diagnostics.hasErrorOccurred())
                throw std::runtime_error("Could not prepare Clang toolchain job:\n" + diagnosticsStream.str());
            if (compilation->getJobs().size() != 1)
                throw std::runtime_error("Expected one Clang toolchain job");
            return compilation;
        }

        void emitObject(const clang::driver::Command& command) {
            llvm::ArrayRef<const char*> args(command.getArguments());
            if (args.empty() || llvm::StringRef(args.front()) != "-cc1")
                throw std::runtime_error("Expected a Clang frontend job for the CUDA runtime");
            auto invocation = std::make_shared<clang::CompilerInvocation>();
            if (!clang::CompilerInvocation::CreateFromArgs(*invocation, args.drop_front(), diagnostics,
                                                           BLINK_CLANG_EXECUTABLE))
                throw std::runtime_error("Could not prepare CUDA runtime compilation:\n" + diagnosticsStream.str());

            clang::CompilerInstance compiler;
            compiler.setInvocation(std::move(invocation));
            compiler.createDiagnostics(&printer, false);
            clang::EmitObjAction emit;
            if (!compiler.ExecuteAction(emit))
                throw std::runtime_error("Could not compile the CUDA runtime:\n" + diagnosticsStream.str());
        }
    };

    std::string cudaPath(llvm::StringRef root, llvm::ArrayRef<llvm::StringRef> components) {
        llvm::SmallString<128> path(root);
        for (auto component : components)
            llvm::sys::path::append(path, component);
        return path.str().str();
    }

    void compileCudaRuntime(ClangJobs& clang, llvm::StringRef cudaRoot, const TemporaryOutput& runtimeObject) {
        auto includePath = cudaPath(cudaRoot, {"include"});
        if (!llvm::sys::fs::is_regular_file(cudaPath(includePath, {"cuda.h"})))
            throw std::runtime_error("CUDA headers not found in " + includePath +
                                     ". Set CUDA_HOME to the CUDA Toolkit directory.");

        TemporaryOutput source("blink-cuda-runtime-%%%%%%.c");
        source.write([](llvm::raw_fd_ostream& output) { output << blinkCudaLaunchSource; });
        auto compile = clang.plan(
            {"-c", "-fPIC", "-O2", "-I", includePath.c_str(), source.path().data(), "-o", runtimeObject.path().data()});
        clang.emitObject(*compile->getJobs().begin());
    }

} // namespace

void linkELF(llvm::ArrayRef<const char*> arguments) {
    llvm::SmallVector<const char*, 32> argv{"ld.lld"};
    argv.append(arguments.begin(), arguments.end());
    std::string              diagnostics;
    llvm::raw_string_ostream errors(diagnostics);
    // LLVM 16 leaves the driver context for its caller to destroy. Blink may
    // link a HIP image and a host executable in the same process.
    struct ResetLinker {
        ~ResetLinker() { lld::CommonLinkerContext::destroy(); }
    } reset;
    if (!lld::elf::link(argv, llvm::nulls(), errors, false, false))
        throw std::runtime_error("ELF link failed:\n" + errors.str());
    llvm::errs() << errors.str();
}

void linkNativeExecutable(CompilationModule& host, llvm::StringRef filename, bool cuda) {
    const llvm::Triple triple(host.ir().getTargetTriple());
    if (!triple.isOSLinux())
        throw std::runtime_error("Linking a native executable is supported on Linux ELF hosts");

    TemporaryOutput object("blink-host-%%%%%%.o");
    object.write([&](llvm::raw_fd_ostream& output) { host.writeObject(output); });

    ClangJobs                         clang(triple.str());
    std::optional<TemporaryOutput>    runtimeObject;
    std::string                       cudaLibrary;
    llvm::SmallVector<const char*, 8> args{"-pie", object.path().data()};
    if (cuda) {
        const char*     configuredRoot = std::getenv("CUDA_HOME");
        llvm::StringRef cudaRoot       = configuredRoot && *configuredRoot ? configuredRoot : "/usr/local/cuda";
        runtimeObject.emplace("blink-cuda-runtime-%%%%%%.o");
        compileCudaRuntime(clang, cudaRoot, *runtimeObject);
        cudaLibrary = "-L" + cudaPath(cudaRoot, {"lib64", "stubs"});
        args.append({runtimeObject->path().data(), cudaLibrary.c_str(), "-lcuda"});
    }

    // Give Clang an ordinary link invocation so it locates the native CRT,
    // libc, GCC runtime and dynamic loader using the host's toolchain rules.
    TemporaryOutput executable((filename + "-%%%%%%").str());
    args.append({"-lm", "-o", executable.path().data()});
    auto        compilation = clang.plan(args);
    const auto& command     = *compilation->getJobs().begin();
    if (command.getSource().getKind() != clang::driver::Action::LinkJobClass)
        throw std::runtime_error("Expected a Clang linker job for the native executable");
    linkELF(command.getArguments());
    executable.publish(filename);
}
