//===- BPFRenumberPassThrough.cpp - Renumber bpf passthrough calls --------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// Separately compiled modules number their __builtin_bpf_passthrough() calls
// from 0. After the modules are linked (e.g., with llvm-link), give the calls
// unique numbers again, so that optimizations do not merge them.
//
//===----------------------------------------------------------------------===//

#include "BPF.h"
#include "BPFCORE.h"
#include "llvm/ADT/STLExtras.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/IntrinsicsBPF.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/PassManager.h"

#define DEBUG_TYPE "bpf-renumber-passthrough"

using namespace llvm;

PreservedAnalyses BPFRenumberPassThroughPass::run(Module &M,
                                                  ModuleAnalysisManager &AM) {
  if (none_of(M.functions(), [](const Function &F) {
        return F.getIntrinsicID() == Intrinsic::bpf_passthrough;
      }))
    return PreservedAnalyses::all();

  // Number the calls in the order of the functions and their instructions, so
  // that the numbers do not depend on the order of uses.
  bool Changed = false;
  for (Function &F : M) {
    for (Instruction &I : instructions(F)) {
      auto *II = dyn_cast<IntrinsicInst>(&I);
      if (!II || II->getIntrinsicID() != Intrinsic::bpf_passthrough)
        continue;
      II->setArgOperand(0, ConstantInt::get(II->getArgOperand(0)->getType(),
                                            BPFCoreSharedInfo::SeqNum++));
      Changed = true;
    }
  }
  if (!Changed)
    return PreservedAnalyses::all();
  PreservedAnalyses PA;
  PA.preserveSet<CFGAnalyses>();
  return PA;
}
