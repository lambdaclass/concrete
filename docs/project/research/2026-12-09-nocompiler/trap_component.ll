target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i8:8:32-i16:16:32-i64:64-i128:128-n32:64-S128-Fn32"
target triple = "aarch64-unknown-linux-gnu"
declare {i8, i1} @llvm.uadd.with.overflow.i8(i8, i8)

define i32 @concrete_body() {
b0:
  br label %b1
b1:
  %o0 = call {i8, i1} @llvm.uadd.with.overflow.i8(i8 100, i8 50)
  %r0 = extractvalue {i8, i1} %o0, 0
  %r1 = extractvalue {i8, i1} %o0, 1
  br i1 %r1, label %b2, label %b3
b2:
  ret i32 256
b3:
  %r2 = phi i8 [ %r0, %b1 ]
  %o3 = call {i8, i1} @llvm.uadd.with.overflow.i8(i8 %r2, i8 106)
  %r3 = extractvalue {i8, i1} %o3, 0
  %r4 = extractvalue {i8, i1} %o3, 1
  br i1 %r4, label %b4, label %b5
b4:
  ret i32 257
b5:
  %r5 = phi i8 [ %r3, %b3 ]
  %r6 = phi i8 [ %r2, %b3 ]
  %r7 = phi i8 [ 106, %b3 ]
  %o8 = call {i8, i1} @llvm.uadd.with.overflow.i8(i8 %r6, i8 %r7)
  %r8 = extractvalue {i8, i1} %o8, 0
  %r9 = extractvalue {i8, i1} %o8, 1
  br i1 %r9, label %b6, label %b7
b6:
  ret i32 258
b7:
  %r10 = phi i8 [ %r8, %b5 ]
  %r11 = phi i8 [ %r6, %b5 ]
  %r12 = phi i8 [ %r7, %b5 ]
  %r13 = phi i8 [ %r5, %b5 ]
  %o14 = call {i8, i1} @llvm.uadd.with.overflow.i8(i8 %r13, i8 %r10)
  %r14 = extractvalue {i8, i1} %o14, 0
  %r15 = extractvalue {i8, i1} %o14, 1
  br i1 %r15, label %b8, label %b9
b8:
  ret i32 259
b9:
  %r16 = phi i8 [ %r14, %b7 ]
  %r17 = phi i8 [ %r11, %b7 ]
  %r18 = phi i8 [ %r12, %b7 ]
  %r19 = phi i8 [ %r13, %b7 ]
  %r20 = phi i8 [ %r10, %b7 ]
  %ret9 = zext i8 %r16 to i32
  ret i32 %ret9
}
