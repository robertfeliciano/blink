#include <codegen/generator.h>
#include <codegen/gpu.h>
#include <codegen/module.h>
#include <codegen/native.h>
#include <llvm/ADT/STLExtras.h>
#include <llvm/Config/llvm-config.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/IntrinsicsNVPTX.h>
#include <llvm/IR/LegacyPassManager.h>
#include <llvm/IR/Verifier.h>
#include <llvm/MC/MCSubtargetInfo.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Support/DynamicLibrary.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/MemoryBuffer.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/TargetParser/Triple.h>
#include <stdexcept>
#include <string>

namespace {

    constexpr llvm::StringLiteral cudaTriple = "nvptx64-nvidia-cuda";

#if LLVM_VERSION_MAJOR >= 18
    constexpr auto assemblyFile = llvm::CodeGenFileType::AssemblyFile;
#else
    constexpr auto assemblyFile = llvm::CGFT_AssemblyFile;
#endif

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

    [[noreturn]] void cudaDetectionError(llvm::StringRef detail) {
        throw std::runtime_error("Could not detect CUDA architecture: " + detail.str() +
                                 ". Pass --cuda-arch with an explicit target.");
    }

    std::string detectCUDAArchitecture() {
        auto driver = llvm::sys::DynamicLibrary::getPermanentLibrary("libcuda.so.1");
        if (!driver.isValid())
            cudaDetectionError("could not load the NVIDIA driver (libcuda.so.1)");

        // CUDA Driver API signatures and attributes used without CUDA Toolkit headers.
        using Init                           = int (*)(unsigned int);
        using GetDevice                      = int (*)(int*, int);
        using GetAttribute                   = int (*)(int*, int, int);
        constexpr int computeCapabilityMajor = 75;
        constexpr int computeCapabilityMinor = 76;
        constexpr int cudaSuccess            = 0;
        constexpr int cudaErrorNoDevice      = 100;

        auto init         = reinterpret_cast<Init>(driver.getAddressOfSymbol("cuInit"));
        auto getDevice    = reinterpret_cast<GetDevice>(driver.getAddressOfSymbol("cuDeviceGet"));
        auto getAttribute = reinterpret_cast<GetAttribute>(driver.getAddressOfSymbol("cuDeviceGetAttribute"));
        if (!init || !getDevice || !getAttribute)
            cudaDetectionError("the NVIDIA driver is missing device query functions");

        const int status = init(0);
        if (status == cudaErrorNoDevice)
            cudaDetectionError("no visible CUDA device");
        if (status != cudaSuccess)
            cudaDetectionError("NVIDIA driver initialization failed (cuInit returned " + std::to_string(status) + ")");

        // The launch runtime also selects CUDA device 0.
        int device = 0;
        if (getDevice(&device, 0) != cudaSuccess)
            cudaDetectionError("could not select the first visible CUDA device");

        int major = 0;
        int minor = 0;
        if (getAttribute(&major, computeCapabilityMajor, device) != cudaSuccess ||
            getAttribute(&minor, computeCapabilityMinor, device) != cudaSuccess)
            cudaDetectionError("could not query the compute capability of CUDA device 0");

        return "sm_" + std::to_string(major) + std::to_string(minor);
    }

    TargetConfig cudaTargetConfig(llvm::StringRef cpu) {
        std::string error;
        const auto* target = llvm::TargetRegistry::lookupTarget(cudaTriple.str(), error);
        if (!target)
            throw std::runtime_error(error);
        std::unique_ptr<llvm::MCSubtargetInfo> subtarget(target->createMCSubtargetInfo(cudaTriple, "", ""));
        if (!subtarget || !subtarget->isCPUStringValid(cpu))
            throw std::runtime_error("Unsupported GPU architecture " + cpu.str() + " for " + cudaTriple.str());
        return {cudaTriple.str(), cpu.str(), "", std::nullopt};
    }

    // Discard partial files on failure. Keep temporary outputs beside the final
    // paths so publishing uses a rename on the same filesystem.
    class GPUOutput {
        llvm::sys::fs::TempFile file;

        static llvm::sys::fs::TempFile create(llvm::StringRef model) {
            auto file = llvm::sys::fs::TempFile::create(model);
            if (!file)
                throw std::runtime_error(llvm::toString(file.takeError()));
            return std::move(*file);
        }

      public:
        explicit GPUOutput(llvm::StringRef model) : file(create(model)) {}
        ~GPUOutput() { llvm::consumeError(file.discard()); }

        int             descriptor() const { return file.FD; }
        llvm::StringRef path() const { return file.TmpName; }

        void publish(llvm::StringRef filename) {
            if (auto error = file.keep(filename))
                throw std::runtime_error(llvm::toString(std::move(error)));
        }
    };

    void prepareKernels(llvm::Module& module, const Program& program) {
        for (const auto& declaration : program.functions) {
            auto* function = module.getFunction(declaration.fname);
            // A CUDA function can reach a barrier through any of its device helpers.
            function->addFnAttr(llvm::Attribute::Convergent);
            if (!llvm::is_contained(declaration.annotations, "global"))
                continue;
            function->setLinkage(llvm::GlobalValue::ExternalLinkage);
            function->setCallingConv(llvm::CallingConv::PTX_Kernel);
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

    llvm::DataLayout writePTX(const Program& program, const TargetConfig& config, const GPUOutput& file) {
        CompilationModule device("Blink GPU", config);
        llvm::Intrinsic::getDeclaration(&device.ir(), llvm::Intrinsic::nvvm_barrier0);
        Generator(device.ir()).codegenProgram(program);
        prepareKernels(device.ir(), program);
        validateDeviceIR(device.ir());
        device.optimize(program.optimizationLevel);

        llvm::raw_fd_ostream output(file.descriptor(), false);
        {
            llvm::legacy::PassManager emitter;
            if (device.targetMachine().addPassesToEmitFile(emitter, output, nullptr, assemblyFile))
                throw std::runtime_error("LLVM cannot emit code for " + config.triple);
            emitter.run(device.ir());
        }
        output.flush();
        if (const auto error = output.error()) {
            output.clear_error();
            throw std::runtime_error("Could not write " + file.path().str() + ": " + error.message());
        }
        return device.ir().getDataLayout();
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

} // namespace

void emitCUDAImage(const Program& program, llvm::StringRef cudaCPU, const Program* host) {
    initializeCUDA();
    const auto arch   = cudaCPU == "native" ? detectCUDAArchitecture() : cudaCPU.str();
    const auto config = cudaTargetConfig(arch);
    GPUOutput  ptx("new_output.ptx-%%%%%%");
    const auto cudaDataLayout = writePTX(program, config, ptx);

    if (host) {
        auto image = llvm::MemoryBuffer::getFile(ptx.path());
        if (!image)
            throw std::runtime_error("Could not read the generated CUDA image: " + image.getError().message());
        emitNativeIR(*host, "new_output.ll", (*image)->getBuffer(), &cudaDataLayout);
    }

    ptx.publish("new_output.ptx");
}

Value* ExpToLLVisitor::operator()(const EGpuBuiltin& builtin) {
    const llvm::Triple triple(gen.mod->getTargetTriple());
    if (triple.isNVPTX())
        return codegenCUDABuiltin(gen, builtin);
    throw std::runtime_error("GPU built-in reached native code generation");
}
