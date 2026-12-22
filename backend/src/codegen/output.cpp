#include <codegen/output.h>
#include <stdexcept>

namespace {

    llvm::sys::fs::TempFile createTemporary(llvm::StringRef model) {
        auto file = llvm::sys::fs::TempFile::create(model);
        if (!file)
            throw std::runtime_error(llvm::toString(file.takeError()));
        return std::move(*file);
    }

} // namespace

TemporaryOutput::TemporaryOutput(llvm::StringRef model) : file(createTemporary(model)) {}

TemporaryOutput::~TemporaryOutput() {
    llvm::consumeError(file.discard());
}

void TemporaryOutput::write(llvm::function_ref<void(llvm::raw_fd_ostream&)> emit) const {
    llvm::raw_fd_ostream output(file.FD, false);
    emit(output);
    output.flush();
    if (auto error = output.error()) {
        output.clear_error();
        throw std::runtime_error("Could not write " + path().str() + ": " + error.message());
    }
}

void TemporaryOutput::publish(llvm::StringRef filename) {
    if (auto error = file.keep(filename))
        throw std::runtime_error(llvm::toString(std::move(error)));
}
