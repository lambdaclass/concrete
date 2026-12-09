target datalayout = "e-m:e-p270:32:32-p271:32:32-p272:64:64-i8:8:32-i16:16:32-i64:64-i128:128-n32:64-S128-Fn32"
target triple = "aarch64-unknown-linux-gnu"

define i32 @concrete_body() {
b0:
  br label %b1
b1:
  %r0 = add i8 20, 22
  %ret1 = zext i8 %r0 to i32
  ret i32 %ret1
}
