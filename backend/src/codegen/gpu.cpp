#include <codegen/generator.h>
#include <codegen/gpu.h>
#include <codegen/link.h>
#include <codegen/module.h>
#include <codegen/native.h>
#include <codegen/output.h>
#include <llvm/ADT/STLExtras.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/IntrinsicsAMDGPU.h>
#include <llvm/IR/IntrinsicsNVPTX.h>
#include <llvm/IR/Verifier.h>
#include <llvm/MC/MCSubtargetInfo.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/TargetParser/Triple.h>
#include <stdexcept>

namespace {

    constexpr llvm::StringLiteral cudaTriple = "nvptx64-nvidia-cuda";
    constexpr llvm::StringLiteral hipTriple  = "amdgcn-amd-amdhsa";

    void initializeCUDA() {
#ifdef BLINK_ENABLE_NVPTX
        static const bool initialized = [] {
            LLVMInitializeNVPTXTargetInfo();
            LLVMInitializeNVPTXTarget();
            LLVMInitializeNVPTXTargetMC();
            LLVMInitializeNVPTXAsmPrinter();
            return true;
        }();
#else
        throw std::runtime_error("This LLVM installation does not include the NVPTX target");
#endif
    }

    void initializeHIP() {
#ifdef BLINK_ENABLE_AMDGPU
        static const bool initialized = [] {
            LLVMInitializeAMDGPUTargetInfo();
            LLVMInitializeAMDGPUTarget();
            LLVMInitializeAMDGPUTargetMC();
            LLVMInitializeAMDGPUAsmPrinter();
            return true;
        }();
#else
        throw std::runtime_error("This LLVM installation does not include the AMDGPU target");
#endif
    }

    TargetConfig gpuTargetConfig(llvm::StringRef triple, llvm::StringRef cpu) {
        std::string error;
        const auto* target = llvm::TargetRegistry::lookupTarget(triple.str(), error);
        if (!target)
            throw std::runtime_error(error);
        std::unique_ptr<llvm::MCSubtargetInfo> subtarget(target->createMCSubtargetInfo(triple, "", ""));
        if (!subtarget || !subtarget->isCPUStringValid(cpu))
            throw std::runtime_error("Unsupported GPU architecture " + cpu.str() + " for " + triple.str());
        return {triple.str(), cpu.str(), "", std::nullopt};
    }

    void prepareKernels(llvm::Module& module, const Program& program, llvm::CallingConv::ID convention) {
        for (const auto& declaration : program.functions) {
            if (!llvm::is_contained(declaration.annotations, "global"))
                continue;
            auto* function = module.getFunction(declaration.fname);
            function->setLinkage(llvm::GlobalValue::ExternalLinkage);
            function->setCallingConv(convention);
        }
    }

    void validateDeviceIR(const llvm::Module& module) {
        std::string              verification;
        llvm::raw_string_ostream diagnostics(verification);
        if (llvm::verifyModule(module, &diagnostics))
            throw std::runtime_error("Invalid GPU LLVM IR: " + verification);

        const auto isWide = [](const llvm::Value& value) { return value.getType()->isIntegerTy(128); };
        for (const auto& function : module) {
            if (function.getIntrinsicID() == llvm::Intrinsic::pow)
                throw std::runtime_error("Floating-point exponentiation in GPU code requires device math libraries");
            if (function.getReturnType()->isIntegerTy(128) || llvm::any_of(function.args(), isWide))
                throw std::runtime_error("128-bit integers are not supported in GPU code generation");
            for (const auto& instruction : llvm::instructions(function)) {
                // With opaque pointers, an unused alloca need not have a wide operand.
                const auto* slot = llvm::dyn_cast<llvm::AllocaInst>(&instruction);
                if (isWide(instruction) || (slot && slot->getAllocatedType()->isIntegerTy(128)) ||
                    llvm::any_of(instruction.operands(), [&](const llvm::Use& operand) { return isWide(*operand); }))
                    throw std::runtime_error("128-bit integers are not supported in GPU code generation");
            }
        }
    }

    void writeDeviceImage(const Program& program, const TargetConfig& config, llvm::CallingConv::ID convention,
                          const TemporaryOutput& file) {
        CompilationModule device("Blink GPU", config);
        Generator(device.ir()).codegenProgram(program);
        prepareKernels(device.ir(), program, convention);
        validateDeviceIR(device.ir());
        device.optimize(program.optimizationLevel);

        file.write([&](llvm::raw_fd_ostream& output) {
            if (convention == llvm::CallingConv::PTX_Kernel)
                device.writeAssembly(output);
            else
                device.writeObject(output);
        });
    }

    llvm::Value* callBuiltin(Generator& gen, llvm::Intrinsic::ID id) {
        return gen.builder->CreateCall(llvm::Intrinsic::getDeclaration(gen.mod, id));
    }

    llvm::Value* codegenCUDABuiltin(Generator& gen, const EGpuBuiltin& builtin) {
        using namespace llvm::Intrinsic;
        static constexpr ID registers[][3] = {
            {nvvm_read_ptx_sreg_tid_x, nvvm_read_ptx_sreg_tid_y, nvvm_read_ptx_sreg_tid_z},
            {nvvm_read_ptx_sreg_ctaid_x, nvvm_read_ptx_sreg_ctaid_y, nvvm_read_ptx_sreg_ctaid_z},
            {nvvm_read_ptx_sreg_ntid_x, nvvm_read_ptx_sreg_ntid_y, nvvm_read_ptx_sreg_ntid_z},
            {nvvm_read_ptx_sreg_nctaid_x, nvvm_read_ptx_sreg_nctaid_y, nvvm_read_ptx_sreg_nctaid_z},
        };
        if (builtin.kind == GpuBuiltin::WarpSize)
            return callBuiltin(gen, nvvm_read_ptx_sreg_warpsize);
        return callBuiltin(gen, registers[static_cast<unsigned>(builtin.kind)][builtin.axis]);
    }

    llvm::Value* codegenHIPBuiltin(Generator& gen, const EGpuBuiltin& builtin) {
        using namespace llvm::Intrinsic;
        static constexpr ID workitem[]  = {amdgcn_workitem_id_x, amdgcn_workitem_id_y, amdgcn_workitem_id_z};
        static constexpr ID workgroup[] = {amdgcn_workgroup_id_x, amdgcn_workgroup_id_y, amdgcn_workgroup_id_z};
        switch (builtin.kind) {
            case GpuBuiltin::WarpSize:
                return callBuiltin(gen, amdgcn_wavefrontsize);
            case GpuBuiltin::ThreadIndex:
                return callBuiltin(gen, workitem[builtin.axis]);
            case GpuBuiltin::BlockIndex:
                return callBuiltin(gen, workgroup[builtin.axis]);
            case GpuBuiltin::BlockDimensions:
            case GpuBuiltin::GridDimensions:
                break;
        }

        // The HSA AQL dispatch packet stores three u16 workgroup dimensions
        // at offset 4 and three u32 grid work-item counts at offset 12.
        auto& builder       = *gen.builder;
        auto* packet        = callBuiltin(gen, amdgcn_dispatch_ptr);
        auto  loadDimension = [&](llvm::Type* type, unsigned offset) {
            auto* address = builder.CreateInBoundsGEP(builder.getInt8Ty(), packet, builder.getInt32(offset));
            return builder.CreateLoad(type, address);
        };
        auto* workgroupSize16 = loadDimension(builder.getInt16Ty(), 4 + 2 * builtin.axis);
        auto* workgroupSize   = builder.CreateZExt(workgroupSize16, builder.getInt32Ty());
        if (builtin.kind == GpuBuiltin::BlockDimensions)
            return workgroupSize;

        auto* gridSize = loadDimension(builder.getInt32Ty(), 12 + 4 * builtin.axis);
        // ceil(gridSize / workgroupSize), without overflowing the grid size.
        auto* one = builder.getInt32(1);
        return builder.CreateAdd(builder.CreateUDiv(builder.CreateSub(gridSize, one), workgroupSize), one);
    }

} // namespace

void emitGPUImages(const Program& program, llvm::StringRef cudaCPU, llvm::StringRef hipCPU, const Program* host,
                   bool linkHost) {
    std::optional<TemporaryOutput> ptx;
    if (!cudaCPU.empty()) {
        initializeCUDA();
        auto config = gpuTargetConfig(cudaTriple, cudaCPU);
        ptx.emplace("new_output.ptx-%%%%%%");
        writeDeviceImage(program, config, llvm::CallingConv::PTX_Kernel, *ptx);
    }

    std::optional<TemporaryOutput> hsaco;
    if (!hipCPU.empty()) {
        initializeHIP();
        auto            config = gpuTargetConfig(hipTriple, hipCPU);
        TemporaryOutput object("blink-device-%%%%%%.o");
        hsaco.emplace("new_output.hsaco-%%%%%%");
        writeDeviceImage(program, config, llvm::CallingConv::AMDGPU_KERNEL, object);
        linkELF({"-shared", "--no-undefined", "-o", hsaco->path().data(), object.path().data()});
    }

    std::unique_ptr<llvm::MemoryBuffer> cudaImage;
    if (host) {
        if (!ptx)
            throw std::runtime_error("Compiling a GPU host requires a CUDA image");
        auto image = llvm::MemoryBuffer::getFile(ptx->path());
        if (!image)
            throw std::runtime_error("Could not read the generated CUDA image: " + image.getError().message());
        cudaImage = std::move(*image);
        if (!linkHost)
            emitNativeIR(*host, "new_output.ll", cudaImage->getBuffer());
    }

    if (ptx)
        ptx->publish("new_output.ptx");
    if (hsaco)
        hsaco->publish("new_output.hsaco");
    if (host && linkHost)
        emitNativeExecutable(*host, "new_output.o", cudaImage->getBuffer());
}

Value* ExpToLLVisitor::operator()(const EGpuBuiltin& builtin) {
    const llvm::Triple triple(gen.mod->getTargetTriple());
    if (triple.isNVPTX())
        return codegenCUDABuiltin(gen, builtin);
    if (triple.isAMDGPU())
        return codegenHIPBuiltin(gen, builtin);
    throw std::runtime_error("GPU built-in reached native code generation");
}
