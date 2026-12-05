; RUN: opt -mtriple=bpf-pc-linux -passes=bpf-renumber-passthrough -S %s | FileCheck %s
;
; Calls of llvm.bpf.passthrough() with the same sequence number, e.g., from
; separately compiled modules after linking, get unique numbers.
;
; This IR is hand-written.

define ptr @f1(ptr %p, ptr %q, i1 %c) {
; CHECK-LABEL: define ptr @f1(
; CHECK:         call ptr @llvm.bpf.passthrough.p0.p0(i32 0, ptr %p)
; CHECK:         call ptr @llvm.bpf.passthrough.p0.p0(i32 1, ptr %q)
entry:
  br i1 %c, label %a, label %b
a:
  %x = call ptr @llvm.bpf.passthrough.p0.p0(i32 0, ptr %p)
  ret ptr %x
b:
  %y = call ptr @llvm.bpf.passthrough.p0.p0(i32 0, ptr %q)
  ret ptr %y
}

define i64 @f2(i64 %v) {
; CHECK-LABEL: define i64 @f2(
; CHECK:         call i64 @llvm.bpf.passthrough.i64.i64(i32 2, i64 %v)
entry:
  %x = call i64 @llvm.bpf.passthrough.i64.i64(i32 0, i64 %v)
  ret i64 %x
}

declare ptr @llvm.bpf.passthrough.p0.p0(i32, ptr)
declare i64 @llvm.bpf.passthrough.i64.i64(i32, i64)
