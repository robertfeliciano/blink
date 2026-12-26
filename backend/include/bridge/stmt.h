#pragma once

#include <array>
#include <bridge/exp.h>
#include <bridge/types.h>
#include <caml/mlvalues.h>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

struct Stmt;

struct Assn {
    std::unique_ptr<Exp> lhs;
    std::unique_ptr<Exp> rhs;
    Ty                   ty;
};

struct BlockShared {};

struct VDecl {
    std::string                                     id;
    Ty                                              ty;
    std::variant<std::unique_ptr<Exp>, BlockShared> storage;
    bool                                            is_const;
};

struct Ret {
    std::optional<std::shared_ptr<Exp>> value;
};

struct SCall {
    std::string                       callee;
    std::vector<std::unique_ptr<Exp>> args;
};

struct InterfaceSCall {
    std::unique_ptr<Exp>              receiver;
    unsigned                          slot;
    std::vector<std::unique_ptr<Exp>> args;
    RetTy                             ret;
};

struct If {
    std::unique_ptr<Exp>               cond;
    std::vector<std::unique_ptr<Stmt>> then_branch;
    std::vector<std::unique_ptr<Stmt>> else_branch;
};

struct While {
    std::unique_ptr<Exp>               cond;
    std::vector<std::unique_ptr<Stmt>> body;
};

struct Free {
    std::vector<std::unique_ptr<Exp>> exps;
};

struct Break {};
struct Continue {};

struct CheckedGpuLaunchAxis {
    IntTy       type;
    std::string location;
};

using GpuLaunchAxis = std::variant<uint32_t, CheckedGpuLaunchAxis>;

struct GpuLaunchDimensions {
    std::unique_ptr<Exp>         input;
    std::array<GpuLaunchAxis, 3> axes;
};

struct GpuLaunchArgument {
    std::unique_ptr<Exp>    expression;
    Ty                      type;
    std::optional<uint32_t> directions;
};

struct GpuLaunch {
    std::string                    kernel;
    std::string                    location;
    GpuLaunchDimensions            grid;
    GpuLaunchDimensions            block;
    std::vector<GpuLaunchArgument> args;
};

using StmtVariant = std::variant<Assn, VDecl, Ret, SCall, If, While, Free, Break, Continue, InterfaceSCall, GpuLaunch>;

struct Stmt {
    StmtVariant val;
};

VDecl convert_vdecl(value v);

Stmt convert_stmt(value v);
