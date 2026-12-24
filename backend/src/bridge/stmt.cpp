#include <bridge/exp.h>
#include <bridge/stmt.h>
#include <bridge/types.h>
#include <caml/custom.h>
#include <caml/mlvalues.h>
#include <cuda_launch_abi.h>
#include <iostream>
#include <sstream>
#include <stdexcept>
#include <util/constants.h>

static std::vector<std::unique_ptr<Stmt>> convert_block(value v) {
    std::vector<std::unique_ptr<Stmt>> out;
    while (v != Val_emptylist) {
        value head = Field(v, 0);
        out.push_back(std::make_unique<Stmt>(convert_stmt(head)));
        v = Field(v, 1);
    }
    return out;
}

static GpuLaunchAxis convert_launch_axis(value v) {
    // Default_axis is the only nullary constructor, with the default size 1.
    if (!Is_block(v))
        return uint32_t{1};
    switch (Tag_val(v)) {
        case Constants::LAUNCH_FixedAxis:
            return static_cast<uint32_t>(std::stoul(String_val(Field(v, 0))));
        case Constants::LAUNCH_CheckedAxis:
            return CheckedGpuLaunchAxis{convert_int_ty(Field(v, 0)), String_val(Field(v, 1))};
        default:
            throw std::runtime_error("Unsupported GPU launch axis variant in bridge conversion");
    }
}

static GpuLaunchDimensions convert_launch_dimensions(value v) {
    GpuLaunchDimensions dimensions;
    dimensions.input = std::make_unique<Exp>(convert_exp(Field(v, 0)));
    value axes       = Field(v, 1);
    for (auto& axis : dimensions.axes) {
        if (axes == Val_emptylist)
            throw std::runtime_error("GPU launch dimensions require three axes");
        axis = convert_launch_axis(Field(axes, 0));
        axes = Field(axes, 1);
    }
    if (axes != Val_emptylist)
        throw std::runtime_error("GPU launch dimensions require three axes");
    return dimensions;
}

static std::optional<uint32_t> convert_transfer_directions(value option) {
    if (option == Val_none)
        return std::nullopt;
    // Util.Gpu.buffer_transfer has three nullary constructors in this order.
    switch (Int_val(Field(option, 0))) {
        case 0:
            return BLINK_CUDA_UPLOAD;
        case 1:
            return BLINK_CUDA_DOWNLOAD;
        case 2:
            return BLINK_CUDA_UPLOAD | BLINK_CUDA_DOWNLOAD;
        default:
            throw std::runtime_error("Unknown GPU array transfer direction");
    }
}

Stmt convert_stmt(value v) {
    Stmt result;

    if (Is_block(v)) {
        switch (Tag_val(v)) {
            case Constants::STMT_Assn: { // Assn of exp * exp * ty
                auto lhs   = std::make_unique<Exp>(convert_exp(Field(v, 0)));
                auto rhs   = std::make_unique<Exp>(convert_exp(Field(v, 1)));
                Ty   ty    = convert_ty(Field(v, 2));
                result.val = Assn{std::move(lhs), std::move(rhs), std::move(ty)};
                break;
            }
            case Constants::STMT_Decl: { // Decl of vdecl (id * ty * exp * bool)
                value       vdecl    = Field(v, 0);
                std::string id       = String_val(Field(vdecl, 0));
                Ty          ty       = convert_ty(Field(vdecl, 1));
                auto        init     = std::make_unique<Exp>(convert_exp(Field(vdecl, 2)));
                bool        is_const = Bool_val(Field(vdecl, 3));
                result.val           = VDecl{id, std::move(ty), std::move(init), is_const};
                break;
            }
            case Constants::STMT_Ret: { // Ret of exp option
                value opt = Field(v, 0);
                Ret   r;
                if (Is_block(opt)) {
                    r.value = std::make_shared<Exp>(convert_exp(Field(opt, 0)));
                } else {
                    r.value = std::nullopt;
                }
                result.val = std::move(r);
                break;
            }
            case Constants::STMT_SCall: { // SCall of exp * exp list
                // auto                              callee = std::make_unique<Exp>(convert_exp(Field(v, 0)));
                std::string                       callee = String_val(Field(v, 0));
                value                             args_v = Field(v, 1);
                std::vector<std::unique_ptr<Exp>> args;
                while (args_v != Val_emptylist) {
                    value head = Field(args_v, 0);
                    args.push_back(std::make_unique<Exp>(convert_exp(head)));
                    args_v = Field(args_v, 1);
                }
                result.val = SCall{callee, std::move(args)};
                break;
            }
            case Constants::STMT_InterfaceSCall: {
                auto                              receiver = std::make_unique<Exp>(convert_exp(Field(v, 0)));
                unsigned                          slot     = Int_val(Field(v, 1));
                std::vector<std::unique_ptr<Exp>> args;
                for (value xs = Field(v, 2); xs != Val_emptylist; xs = Field(xs, 1))
                    args.push_back(std::make_unique<Exp>(convert_exp(Field(xs, 0))));
                result.val = InterfaceSCall{std::move(receiver), slot, std::move(args), convert_ret_ty(Field(v, 3))};
                break;
            }
            case Constants::STMT_GpuLaunch: {
                GpuLaunch launch{String_val(Field(v, 0)),
                                 String_val(Field(v, 1)),
                                 convert_launch_dimensions(Field(v, 2)),
                                 convert_launch_dimensions(Field(v, 3)),
                                 {}};
                for (value args = Field(v, 4); args != Val_emptylist; args = Field(args, 1)) {
                    value arg = Field(args, 0);
                    launch.args.push_back({std::make_unique<Exp>(convert_exp(Field(arg, 0))), convert_ty(Field(arg, 1)),
                                           convert_transfer_directions(Field(arg, 2))});
                }
                result.val = std::move(launch);
                break;
            }
            case Constants::STMT_SharedDecl: {
                result.val = SharedDecl{String_val(Field(v, 0)), convert_ty(Field(v, 1)), String_val(Field(v, 2))};
                break;
            }
            case Constants::STMT_If: { // If of exp * block * block
                auto cond   = std::make_unique<Exp>(convert_exp(Field(v, 0)));
                auto then_b = convert_block(Field(v, 1));
                auto else_b = convert_block(Field(v, 2));
                result.val  = If{std::move(cond), std::move(then_b), std::move(else_b)};
                break;
            }
            case Constants::STMT_While: { // While of exp * block
                auto cond  = std::make_unique<Exp>(convert_exp(Field(v, 0)));
                auto body  = convert_block(Field(v, 1));
                result.val = While{std::move(cond), std::move(body)};
                break;
            }
            case Constants::STMT_Free: { // Free of exp list
                std::vector<std::unique_ptr<Exp>> exps;
                value                             exps_v = Field(v, 0);
                while (exps_v != Val_emptylist) {
                    value head = Field(exps_v, 0);
                    exps.push_back(std::make_unique<Exp>(convert_exp(head)));
                    exps_v = Field(exps_v, 1);
                }
                result.val = Free{std::move(exps)};
                break;
            }
            default: {
                throw std::runtime_error("Unsupported stmt variant in bridge conversion");
            }
        }
    } else {
        switch (Int_val(v)) {
            case Constants::CTRL_Break: { // Break
                result.val = Break{};
                break;
            }
            case Constants::CTRL_Continue: { // Continue
                result.val = Continue{};
                break;
            }
            default: {
                throw std::runtime_error("Unsupported stmt variant in bridge conversion");
            }
        }
    }

    return result;
}
