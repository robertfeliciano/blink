#pragma once

#include <bridge/types.h>
#include <caml/mlvalues.h>
#include <memory>
#include <optional>
#include <string>
#include <variant>
#include <vector>

using i128 = __int128;
using u128 = unsigned __int128;

struct Exp;
struct Stmt;

enum class UnOp { Neg, Not, BNeg };

enum class BinOp {
    Add,
    Sub,
    Mul,
    Div,
    At,
    Mod,
    Pow,
    Shl,
    Lshr,
    Ashr,
    Eqeq,
    Neq,
    Lt,
    Lte,
    Gt,
    Gte,
    And,
    Or,
    Xor,
    BXor,
    BAnd,
    BOr
};

struct EBool {
    bool value;
    Ty   ty;
};
struct EInt {
    std::unique_ptr<IntTy> int_ty;
    union {
        i128 s;
        u128 u;
    };
    Ty ty;
};
struct EFloat {
    double  value;
    FloatTy float_ty;
    Ty      ty;
};
struct EStr {
    std::string value;
    Ty          ty;
};
struct EId {
    std::string id;
    Ty          ty;
};

struct ECall {
    std::string                       callee;
    std::vector<std::unique_ptr<Exp>> args;
    Ty                                ty;
};

struct EBop {
    BinOp                op;
    std::unique_ptr<Exp> left;
    std::unique_ptr<Exp> right;
    Ty                   ty;
};

struct EUop {
    UnOp                 op;
    std::unique_ptr<Exp> arg;
    Ty                   ty;
};

struct EIndex {
    std::unique_ptr<Exp> collection;
    std::unique_ptr<Exp> index;
    Ty                   ty; // type of element, e.g. i32
};

struct EArray {
    std::vector<std::unique_ptr<Exp>> elements;
    Ty                                ty; // array type: [t x n], e.g. [i32 x 5]
    bool                              on_heap = false;
};

struct ECast {
    std::unique_ptr<Exp> expr;
    Ty                   ty;
};

struct EProj {
    std::unique_ptr<Exp> obj;
    std::string          field;
    Ty                   ty;
};

struct EObjInit {
    std::string                                               id;
    std::vector<std::pair<std::string, std::unique_ptr<Exp>>> fields;
    Ty                                                        ty;
};

struct ENull {
    Ty ty;
};

struct EConditional {
    std::unique_ptr<Exp>               condition;
    std::vector<std::shared_ptr<Stmt>> then_prelude;
    std::unique_ptr<Exp>               then_value;
    std::vector<std::shared_ptr<Stmt>> else_prelude;
    std::unique_ptr<Exp>               else_value;
    Ty                                 ty;
};

struct EInterfaceCast {
    std::unique_ptr<Exp> expr;
    std::string          cname;
    std::string          iname;
    Ty                   ty;
};

struct EInterfaceCall {
    std::unique_ptr<Exp>              receiver;
    unsigned                          slot;
    std::vector<std::unique_ptr<Exp>> args;
    Ty                                ty;
};

struct EInterfaceProj {
    std::unique_ptr<Exp> receiver;
    unsigned             slot;
    Ty                   ty;
};

struct ETuple {
    std::vector<std::unique_ptr<Exp>> elements;
    Ty                                ty;
};

struct ETupleProj {
    std::unique_ptr<Exp> tuple;
    unsigned             index;
    Ty                   ty;
};

enum class GpuBuiltin { ThreadIndex, BlockIndex, BlockDimensions, GridDimensions, WarpSize };

struct EGpuBuiltin {
    GpuBuiltin kind;
    unsigned   axis;
    Ty         ty;
};

using ExpVariant =
    std::variant<EBool, EInt, EFloat, EStr, EId, ECall, EBop, EUop, EIndex, EArray, ECast, EProj, EObjInit, ENull,
                 EConditional, EInterfaceCast, EInterfaceCall, EInterfaceProj, ETuple, ETupleProj, EGpuBuiltin>;

struct Exp {
    ExpVariant val;
};

Exp convert_exp(value v);

template <typename... Alts, typename... Ts> constexpr bool holds_any_of(const std::variant<Ts...>& v) noexcept {
    return (std::holds_alternative<Alts>(v) || ...);
}
