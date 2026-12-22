#pragma once

#include <llvm/ADT/ArrayRef.h>
#include <llvm/ADT/StringRef.h>

class CompilationModule;

void linkELF(llvm::ArrayRef<const char*> arguments);
void linkNativeExecutable(CompilationModule& host, llvm::StringRef filename, bool cuda);
