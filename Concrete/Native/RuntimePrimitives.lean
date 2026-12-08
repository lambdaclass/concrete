import Lean.Compiler.ExternAttr

open Lean

namespace Concrete.Native

/-- Exact declaration and runtime symbol pairs reachable from the two CLI roots in the
pinned toolchain. Each entry records the operation supplied by the runtime. -/
def permittedRuntimePrimitives : NameMap (List ExternEntry) :=
  ([
    (`Array.emptyWithCapacity, "lean_mk_empty_array_with_capacity"), -- Allocate an empty array with reserved capacity.
    (`Array.get!Internal, "lean_array_get"), -- Read an array element or report a bounds error.
    (`Array.get!InternalBorrowed, "lean_array_get_borrowed"), -- Borrow an indexed element or report a bounds error.
    (`Array.getInternal, "lean_array_fget"), -- Read an array element using a bounds proof.
    (`Array.getInternalBorrowed, "lean_array_fget_borrowed"), -- Borrow an array element using a bounds proof.
    (`Array.mk, "lean_array_mk"), -- Construct an array from a list.
    (`Array.mkEmpty, "lean_mk_empty_array_with_capacity"), -- Allocate an empty array with reserved capacity.
    (`Array.pop, "lean_array_pop"), -- Remove the last element of arrays.
    (`Array.propagateMark, "lean_array_propagate_mark"), -- Preserve the array runtime sharing mark.
    (`Array.push, "lean_array_push"), -- Append an element to arrays.
    (`Array.replicate, "lean_mk_array"), -- Allocate an array filled with one value.
    (`Array.set, "lean_array_fset"), -- Replace an indexed element of arrays.
    (`Array.set!, "lean_array_set"), -- Replace an indexed element or report an error for arrays.
    (`Array.size, "lean_array_get_size"), -- Read the size of arrays.
    (`Array.swap, "lean_array_fswap"), -- Exchange two array elements.
    (`Array.toList, "lean_array_to_list"), -- Convert an array to a list.
    (`Array.uget, "lean_array_uget"), -- Read an array element by machine index.
    (`Array.ugetBorrowed, "lean_array_uget_borrowed"), -- Borrow an array element by machine index.
    (`Array.uset, "lean_array_uset"), -- Update an array element by machine index.
    (`Array.usize, "lean_array_size"), -- Read the array size as a machine index.
    (`BaseIO.asTask, "lean_io_as_task"), -- Run an IO action as a runtime task.
    (`ByteArray.beq, "lean_sarray_dec_eq"), -- Test equality of byte arrays.
    (`ByteArray.copySlice, "lean_byte_array_copy_slice"), -- Copy a range of bytes.
    (`ByteArray.data, "lean_byte_array_data"), -- Expose the byte array backing data.
    (`ByteArray.decEq, "lean_sarray_dec_eq"), -- Test equality of byte arrays.
    (`ByteArray.emptyWithCapacity, "lean_mk_empty_byte_array"), -- Reserve storage for byte arrays.
    (`ByteArray.get, "lean_byte_array_fget"), -- Read an indexed element of byte arrays.
    (`ByteArray.get!, "lean_byte_array_get"), -- Read an indexed element or report an error for byte arrays.
    (`ByteArray.mk, "lean_byte_array_mk"), -- Construct a byte array from backing data.
    (`ByteArray.push, "lean_byte_array_push"), -- Append an element to byte arrays.
    (`ByteArray.size, "lean_byte_array_size"), -- Read the size of byte arrays.
    (`ByteArray.validateUTF8, "lean_string_validate_utf8"), -- Validate UTF-8 bytes.
    (`Char.ofNatAux, "lean_uint32_of_nat"), -- Represent a Unicode scalar as a runtime character.
    (`IO.FS.Handle.flush, "lean_io_prim_handle_flush"), -- Flush a filesystem handle.
    (`IO.FS.Handle.mk, "lean_io_prim_handle_mk"), -- Open a filesystem handle.
    (`IO.FS.Handle.putStr, "lean_io_prim_handle_put_str"), -- Write text to a filesystem handle.
    (`IO.FS.Handle.read, "lean_io_prim_handle_read"), -- Read bytes from a filesystem handle.
    (`IO.FS.Handle.write, "lean_io_prim_handle_write"), -- Write bytes to a filesystem handle.
    (`IO.FS.createDir, "lean_io_create_dir"), -- Create a directory.
    (`IO.FS.realPath, "lean_io_realpath"), -- Resolve a filesystem path.
    (`IO.FS.removeDir, "lean_io_remove_dir"), -- Remove an empty directory.
    (`IO.FS.removeFile, "lean_io_remove_file"), -- Remove a filesystem entry.
    (`IO.FS.rename, "lean_io_rename"), -- Rename a filesystem entry.
    (`IO.Process.Child.takeStdin, "lean_io_process_child_take_stdin"), -- Take ownership of the spawned child input stream.
    (`IO.Process.Child.wait, "lean_io_process_child_wait"), -- Wait for a spawned child and read its exit status.
    (`IO.Process.getPID, "lean_io_process_get_pid"), -- Read the current process ID for staging names.
    (`IO.Process.spawn, "lean_io_process_spawn"), -- Start the child job through AuthorizedJob.start.
    (`IO.appPath, "lean_io_app_path"), -- Read the running executable path.
    (`IO.getEnv, "lean_io_getenv"), -- Read an inherited environment variable.
    (`IO.getStderr, "lean_get_stderr"), -- Obtain the standard error stream.
    (`IO.getStdin, "lean_get_stdin"), -- Obtain the standard input stream.
    (`IO.getStdout, "lean_get_stdout"), -- Obtain the standard output stream.
    (`Int.add, "lean_int_add"), -- Add integers.
    (`Int.decEq, "lean_int_dec_eq"), -- Test equality of integers.
    (`Int.decLe, "lean_int_dec_le"), -- Test less-than-or-equal for integers.
    (`Int.decLt, "lean_int_dec_lt"), -- Test strict order for integers.
    (`Int.ediv, "lean_int_ediv"), -- Divide integers with Euclidean rounding.
    (`Int.emod, "lean_int_emod"), -- Compute the Euclidean integer remainder.
    (`Int.mul, "lean_int_mul"), -- Multiply integers.
    (`Int.natAbs, "lean_nat_abs"), -- Read an integer magnitude.
    (`Int.neg, "lean_int_neg"), -- Negate an integer.
    (`Int.negSucc, "lean_int_neg_succ_of_nat"), -- Construct a negative integer from its predecessor magnitude.
    (`Int.ofNat, "lean_nat_to_int"), -- Construct Int from a natural number.
    (`Int.sub, "lean_int_sub"), -- Subtract integers.
    (`Int.tdiv, "lean_int_div"), -- Divide integers with truncation toward zero.
    (`Int.tmod, "lean_int_mod"), -- Compute the truncated integer remainder.
    (`Lean.Name.beq, "lean_name_eq"), -- Compare Lean names for equality.
    (`Nat.add, "lean_nat_add"), -- Add natural numbers.
    (`Nat.beq, "lean_nat_dec_eq"), -- Test equality of natural numbers.
    (`Nat.ble, "lean_nat_dec_le"), -- Test less-than-or-equal for natural numbers.
    (`Nat.decEq, "lean_nat_dec_eq"), -- Test equality of natural numbers.
    (`Nat.decLe, "lean_nat_dec_le"), -- Test less-than-or-equal for natural numbers.
    (`Nat.decLt, "lean_nat_dec_lt"), -- Test strict order for natural numbers.
    (`Nat.div, "lean_nat_div"), -- Divide natural numbers.
    (`Nat.land, "lean_nat_land"), -- Compute bitwise AND for natural numbers.
    (`Nat.log2, "lean_nat_log2"), -- Compute the floor of the binary logarithm.
    (`Nat.lor, "lean_nat_lor"), -- Compute bitwise OR for natural numbers.
    (`Nat.mod, "lean_nat_mod"), -- Compute a remainder for natural numbers.
    (`Nat.mul, "lean_nat_mul"), -- Multiply natural numbers.
    (`Nat.pow, "lean_nat_pow"), -- Exponentiate natural numbers.
    (`Nat.pred, "lean_nat_pred"), -- Compute the saturating predecessor of a natural number.
    (`Nat.shiftLeft, "lean_nat_shiftl"), -- Shift left natural numbers.
    (`Nat.shiftRight, "lean_nat_shiftr"), -- Shift right natural numbers.
    (`Nat.sub, "lean_nat_sub"), -- Subtract natural numbers.
    (`Nat.xor, "lean_nat_lxor"), -- Compute bitwise XOR for natural numbers.
    (`ST.Prim.Ref.get, "lean_st_ref_get"), -- Read a mutable state reference.
    (`ST.Prim.Ref.swap, "lean_st_ref_swap"), -- Exchange the contents of a mutable state reference.
    (`ST.Prim.mkRef, "lean_st_mk_ref"), -- Allocate a mutable state reference.
    (`String.Internal.append, "lean_string_append"), -- Concatenate strings.
    (`String.Internal.contains, "lean_string_contains"), -- Test whether a string contains a character.
    (`String.Internal.extract, "lean_string_utf8_extract"), -- Extract a range of strings.
    (`String.Internal.foldl, "lean_string_foldl"), -- Fold over the characters of a string.
    (`String.Internal.isEmpty, "lean_string_isempty"), -- Test whether a string is empty.
    (`String.Internal.length, "lean_string_length"), -- Count the characters in a string.
    (`String.Internal.next, "lean_string_utf8_next"), -- Advance a UTF-8 byte position.
    (`String.Internal.offsetOfPos, "lean_string_offsetofpos"), -- Find a byte offset for a string position.
    (`String.Internal.posOf, "lean_string_posof"), -- Find the position of a character in a string.
    (`String.Internal.pushn, "lean_string_pushn"), -- Append a repeated character.
    (`String.Pos.Raw.atEnd, "lean_string_utf8_at_end"), -- Test whether a byte position is at the string end.
    (`String.Pos.Raw.extract, "lean_string_utf8_extract"), -- Extract a range of raw string positions.
    (`String.Pos.Raw.get, "lean_string_utf8_get"), -- Read the character at a raw UTF-8 position.
    (`String.Pos.Raw.isValid, "lean_string_is_valid_pos"), -- Test whether a raw UTF-8 position is valid.
    (`String.Pos.Raw.next, "lean_string_utf8_next"), -- Advance a raw UTF-8 position.
    (`String.Pos.Raw.prev, "lean_string_utf8_prev"), -- Retreat a raw UTF-8 position.
    (`String.Pos.Raw.set, "lean_string_utf8_set"), -- Replace the character at a raw UTF-8 position.
    (`String.Pos.next, "lean_string_utf8_next_fast"), -- Advance a UTF-8 position.
    (`String.Pos.set, "lean_string_utf8_set"), -- Replace the character at a UTF-8 position.
    (`String.Slice.Pattern.Internal.memcmpStr, "lean_string_memcmp"), -- Compare string byte ranges.
    (`String.append, "lean_string_append"), -- Concatenate strings.
    (`String.compare, "lean_string_compare"), -- Compare strings.
    (`String.decEq, "lean_string_dec_eq"), -- Test equality of strings.
    (`String.decidableLT, "lean_string_dec_lt"), -- Test lexicographic order of strings.
    (`String.decodeChar, "lean_string_utf8_get_fast"), -- Decode the character at a UTF-8 position.
    (`String.extract, "lean_string_utf8_extract_fast"), -- Extract a range of strings.
    (`String.getUTF8Byte, "lean_string_get_byte_fast"), -- Read a raw UTF-8 byte.
    (`String.hash, "lean_string_hash"), -- Hash a string.
    (`String.length, "lean_string_length"), -- Count the characters in a string.
    (`String.ofByteArray, "lean_string_from_utf8_unchecked"), -- Construct a string from its validated UTF-8 bytes.
    (`String.ofList, "lean_string_mk"), -- Construct a string from a character list.
    (`String.push, "lean_string_push"), -- Append an element to strings.
    (`String.toByteArray, "lean_string_to_utf8"), -- Read the UTF-8 representation of a string.
    (`String.toList, "lean_string_data"), -- Convert a string to a character list.
    (`String.toUTF8, "lean_string_to_utf8"), -- Read the UTF-8 representation of a string.
    (`String.utf8ByteSize, "lean_string_utf8_byte_size"), -- Count UTF-8 bytes in a string.
    (`System.FilePath.metadata, "lean_io_metadata"), -- Read metadata for a filesystem entry.
    (`System.FilePath.readDir, "lean_io_read_dir"), -- Enumerate directory entries.
    (`System.FilePath.symlinkMetadata, "lean_io_symlink_metadata"), -- Read entry metadata without following the final symlink.
    (`System.Platform.getIsWindows, "lean_system_platform_windows"), -- Query the Windows platform flag.
    (`System.Platform.getNumBits, "lean_system_platform_nbits"), -- Read the platform word width.
    (`Task.get, "lean_task_get_own"), -- Read the result of a runtime task.
    (`UInt16.decLt, "lean_uint16_dec_lt"), -- Test strict order for UInt16 values.
    (`UInt16.lor, "lean_uint16_lor"), -- Compute bitwise OR for UInt16 values.
    (`UInt16.ofNat, "lean_uint16_of_nat"), -- Construct UInt16 from a natural number.
    (`UInt16.shiftLeft, "lean_uint16_shift_left"), -- Shift left UInt16 values.
    (`UInt16.toBitVec, "lean_uint16_to_nat"), -- Convert UInt16 values to BitVec.
    (`UInt16.toUInt32, "lean_uint16_to_uint32"), -- Convert UInt16 values to UInt32.
    (`UInt32.add, "lean_uint32_add"), -- Add UInt32 values.
    (`UInt32.complement, "lean_uint32_complement"), -- Compute the bitwise complement of UInt32 values.
    (`UInt32.decEq, "lean_uint32_dec_eq"), -- Test equality of UInt32 values.
    (`UInt32.decLe, "lean_uint32_dec_le"), -- Test less-than-or-equal for UInt32 values.
    (`UInt32.decLt, "lean_uint32_dec_lt"), -- Test strict order for UInt32 values.
    (`UInt32.land, "lean_uint32_land"), -- Compute bitwise AND for UInt32 values.
    (`UInt32.lor, "lean_uint32_lor"), -- Compute bitwise OR for UInt32 values.
    (`UInt32.ofBitVec, "lean_uint32_of_nat_mk"), -- Construct UInt32 from a bit vector.
    (`UInt32.ofNat, "lean_uint32_of_nat"), -- Construct UInt32 from a natural number.
    (`UInt32.ofNatLT, "lean_uint32_of_nat"), -- Construct UInt32 from a natural number with a bounds proof.
    (`UInt32.shiftLeft, "lean_uint32_shift_left"), -- Shift left UInt32 values.
    (`UInt32.shiftRight, "lean_uint32_shift_right"), -- Shift right UInt32 values.
    (`UInt32.sub, "lean_uint32_sub"), -- Subtract UInt32 values.
    (`UInt32.toBitVec, "lean_uint32_to_nat"), -- Convert UInt32 values to BitVec.
    (`UInt32.toNat, "lean_uint32_to_nat"), -- Convert UInt32 values to Nat.
    (`UInt32.toUInt16, "lean_uint32_to_uint16"), -- Convert UInt32 values to UInt16.
    (`UInt32.toUInt8, "lean_uint32_to_uint8"), -- Convert UInt32 values to UInt8.
    (`UInt32.xor, "lean_uint32_xor"), -- Compute bitwise XOR for UInt32 values.
    (`UInt64.decEq, "lean_uint64_dec_eq"), -- Test equality of UInt64 values.
    (`UInt64.decLe, "lean_uint64_dec_le"), -- Test less-than-or-equal for UInt64 values.
    (`UInt64.decLt, "lean_uint64_dec_lt"), -- Test strict order for UInt64 values.
    (`UInt64.land, "lean_uint64_land"), -- Compute bitwise AND for UInt64 values.
    (`UInt64.ofNat, "lean_uint64_of_nat"), -- Construct UInt64 from a natural number.
    (`UInt64.ofNatLT, "lean_uint64_of_nat"), -- Construct UInt64 from a natural number with a bounds proof.
    (`UInt64.shiftRight, "lean_uint64_shift_right"), -- Shift right UInt64 values.
    (`UInt64.sub, "lean_uint64_sub"), -- Subtract UInt64 values.
    (`UInt64.toBitVec, "lean_uint64_to_nat"), -- Convert UInt64 values to BitVec.
    (`UInt64.toNat, "lean_uint64_to_nat"), -- Convert UInt64 values to Nat.
    (`UInt64.toUSize, "lean_uint64_to_usize"), -- Convert UInt64 values to USize.
    (`UInt64.xor, "lean_uint64_xor"), -- Compute bitwise XOR for UInt64 values.
    (`UInt8.decEq, "lean_uint8_dec_eq"), -- Test equality of UInt8 values.
    (`UInt8.decLe, "lean_uint8_dec_le"), -- Test less-than-or-equal for UInt8 values.
    (`UInt8.decLt, "lean_uint8_dec_lt"), -- Test strict order for UInt8 values.
    (`UInt8.land, "lean_uint8_land"), -- Compute bitwise AND for UInt8 values.
    (`UInt8.ofNat, "lean_uint8_of_nat"), -- Construct UInt8 from a natural number.
    (`UInt8.toBitVec, "lean_uint8_to_nat"), -- Convert UInt8 values to BitVec.
    (`UInt8.toNat, "lean_uint8_to_nat"), -- Convert UInt8 values to Nat.
    (`UInt8.toUInt32, "lean_uint8_to_uint32"), -- Convert UInt8 values to UInt32.
    (`USize.add, "lean_usize_add"), -- Add USize values.
    (`USize.decEq, "lean_usize_dec_eq"), -- Test equality of USize values.
    (`USize.decLt, "lean_usize_dec_lt"), -- Test strict order for USize values.
    (`USize.land, "lean_usize_land"), -- Compute bitwise AND for USize values.
    (`USize.ofNat, "lean_usize_of_nat"), -- Construct USize from a natural number.
    (`USize.ofNatLT, "lean_usize_of_nat"), -- Construct USize from a natural number with a bounds proof.
    (`USize.repr, "lean_string_of_usize"), -- Render a machine-sized unsigned integer.
    (`USize.sub, "lean_usize_sub"), -- Subtract USize values.
    (`USize.toBitVec, "lean_usize_to_nat"), -- Convert USize values to BitVec.
    (`USize.toNat, "lean_usize_to_nat"), -- Convert USize values to Nat.
    (`mixHash, "lean_uint64_mix_hash"), -- Combine runtime hash values.
    (`panicCore, "lean_panic_fn_borrowed") -- Report a runtime panic and return its fallback.
  ] : List (Name × String)).foldl (fun table (name, symbol) =>
    table.insert name [.standard `all symbol]) {}

end Concrete.Native
