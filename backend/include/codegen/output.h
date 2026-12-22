#pragma once

#include <llvm/ADT/STLFunctionalExtras.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/raw_ostream.h>

class TemporaryOutput {
    llvm::sys::fs::TempFile file;

  public:
    explicit TemporaryOutput(llvm::StringRef model);
    ~TemporaryOutput();

    llvm::StringRef path() const { return file.TmpName; }
    void            write(llvm::function_ref<void(llvm::raw_fd_ostream&)> emit) const;
    void            publish(llvm::StringRef filename);
};
