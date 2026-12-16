import Concrete.Backend.LLVMIR

/-!
# The rendered LLVM text determines its items

`render_injective`: two item lists with the same text (`LLVM.render`) are the same list. The
renderer's document helpers are private to the sealed `LLVMIR.lean`, which this file reads and does
not change, so the first part restates them and `item_eq`, `render_prefix`, `render_bytes` and
`render_end` prove the restatement equal to what that file renders. The second part is the proof.
-/

namespace Concrete.Backend.LLVMText

open Concrete.Backend.LLVM
open ConcreteSpec.Core (IntTy)

private def prefixText : NumberPrefix → String
  | .integer => "i"
  | .site => "@.site"
  | .block => "b"
  | .trapSite => "t"
  | .register => "%r"
  | .overflow => "%o"
  | .result => "%ret"

private def numbered (p : NumberPrefix) (n : Nat) : Doc := [.numbered p n]
private def imm (v : Immediate) (after : Separator) : Doc := [.immediate v .space after]

private def text (s : String)
    (valid : s.toList.all (fun c => !c.isDigit && c != '"' && c != ';') = true := by decide) : Doc :=
  [.fragment ⟨s, valid⟩]

private def arithmetic : Arithmetic → Doc
  | .add => text "add"
  | .sub => text "sub"
  | .mul => text "mul"

private def conversion : Conversion → Doc
  | .trunc => text "trunc"
  | .sext => text "sext"
  | .zext => text "zext"

private def comparison : Comparison → Doc
  | .eq => text "eq"
  | .sle => text "sle"
  | .ult => text "ult"

private def typeCode : TypeCode → Doc
  | .integer ty => numbered .integer ty.bits
  | .flag => numbered .integer 1
  | .ptr => text "ptr"
  | .void => text "void"
  | .overflowPair ty => text r"{" ++ numbered .integer ty.bits ++ text ", " ++ numbered .integer 1 ++ text "}"

private def global : Global → Doc
  | .body => text "@concrete_body"
  | .main => text "@main"
  | .writeAll => text "@concrete_rt_write_all"
  | .write => text "@write"
  | .exit => text "@_exit"
  | .abort => text "@abort"
  | .bad => text "@.bad"
  | .site n => numbered .site n
  | .overflow op ty =>
    text "@llvm." ++ (if ty.signed then text "s" else text "u") ++ arithmetic op ++
      text ".with.overflow." ++ typeCode (.integer (Width.ofCore ty))

private def labelName : Label → Doc
  | .block n => numbered .block n
  | .trapSite n => numbered .trapSite n
  | .entry => text "entry"
  | .loop => text "loop"
  | .out => text "out"
  | .wr => text "wr"
  | .more => text "more"
  | .exit => text "exit"
  | .trap => text "trap"
  | .bad => text "bad"

private def localName : Local → Doc
  | .register n => numbered .register n
  | .overflow n => numbered .overflow n
  | .result n => numbered .result n
  | .p => text "%p"
  | .n => text "%n"
  | .pp => text "%pp"
  | .np => text "%np"
  | .nn => text "%nn"
  | .rest => text "%rest"
  | .done => text "%done"
  | .k => text "%k"
  | .bad => text "%bad"
  | .w => text "%w"
  | .ok => text "%ok"
  | .i => text "%i"

private def framed (body : Doc) (after : Separator) : Doc :=
  text " " ++ body ++ [.punctuation after]

private def arg : Argument → Separator → Doc
  | .local name, after => framed (localName name) after
  | .global name, after => framed (global name) after
  | .immediate value, after => imm value after

private def typed (a : TypedArgument) (after : Separator) : Doc :=
  typeCode a.1 ++ arg a.2 after

private def callArgs : List TypedArgument → Doc
  | [] => text ")"
  | [a] => typed a .closeParen
  | a :: b :: rest => typed a .comma ++ text " " ++ callArgs (b :: rest)

private def commaSeparated {α : Type} (f : α → Doc) (xs : List α) : Doc :=
  List.intercalate (text ", ") (xs.map f)

private def assign (dst : Local) : Doc := localName dst ++ text " = "

private def phiArmPieces (arm : Argument × Label) : Doc :=
  text "[" ++ arg arm.1 .comma ++ text " %" ++ labelName arm.2 ++ text " ]"

private def callPieces (result : TypeCode) (fn : Global) (args : List TypedArgument) : Doc :=
  text "call " ++ typeCode result ++ text " " ++ global fn ++ text "(" ++ callArgs args ++ text "\n"

private def instructionPieces : Instruction → Doc
  | .bin dst op ty lhs rhs =>
    assign dst ++ (arithmetic op ++ text " " ++ typeCode ty ++ arg lhs .comma ++ arg rhs .newline)
  | .convert dst op source target =>
    assign dst ++ (conversion op ++ text " " ++ typed source .space ++ text "to " ++ typeCode target ++ text "\n")
  | .call dst result fn args => dst.toList.flatMap assign ++ callPieces result fn args
  | .extract dst ty aggregate index =>
    assign dst ++ (text "extractvalue " ++ typeCode ty ++ arg (.local aggregate) .comma ++
      imm (.natural index) .newline)
  | .phi dst ty arms =>
    assign dst ++ (text "phi " ++ typeCode ty ++ text " " ++
      commaSeparated phiArmPieces arms ++ text "\n")
  | .compare dst op ty lhs rhs =>
    assign dst ++ (text "icmp " ++ comparison op ++ text " " ++ typeCode ty ++ arg lhs .comma ++ arg rhs .newline)
  | .gep dst element base offset =>
    assign dst ++ (text "getelementptr " ++ typeCode element ++ text ", " ++ typed base .comma ++
      text " " ++ typed offset .newline)

private def switchCasePieces (ty : Width) (entry : Immediate × Label) : Doc :=
  typed (.integer ty, .immediate entry.1) .comma ++ text " label %" ++ labelName entry.2

private def terminatorPieces : Terminator → Doc
  | .ret value => text "ret " ++ typed value .newline
  | .retVoid => text "ret void\n"
  | .branch target => text "br label %" ++ labelName target ++ text "\n"
  | .cond flag yes no =>
    text "br " ++ typeCode .flag ++ arg (.local flag) .comma ++ text " label %" ++ labelName yes ++
      text ", label %" ++ labelName no ++ text "\n"
  | .switch ty value fallback cases =>
    text "switch " ++ typeCode (.integer ty) ++ arg (.local value) .comma ++ text " label %" ++ labelName fallback ++ text " [" ++
      (cases.flatMap fun entry => text " " ++ switchCasePieces ty entry) ++ text " ]\n"
  | .unreachable => text "unreachable\n"

-- The stack bound is derived from direct control flow, including dense trap dispatch.
private def defineEndTail : Global → String
  | .main => r#" "no-jump-tables"="true" {"# ++ "\n"
  | _ => r" {" ++ "\n"

private def defineEnd (fn : Global) : String := ")" ++ defineEndTail fn

private def parameterPieces (a : TypeCode × Local) : Doc :=
  typeCode a.1 ++ text " " ++ localName a.2

private def item : Item → Doc
  | .declare result fn args =>
    text "declare " ++ typeCode result ++ text " " ++ global fn ++ text "(" ++
      commaSeparated typeCode args ++ text ")\n"
  | .define internal result fn args =>
    text "define " ++ (if internal then text "internal " else []) ++ typeCode result ++ text " " ++ global fn ++ text "(" ++
      commaSeparated parameterPieces args ++ [.functionEnd fn]
  | .constant name bytes =>
    global name ++ text " = private constant " ++ [.immediate (.natural bytes.size) .bracket .space] ++
      text "x " ++ typeCode (.integer .u8) ++ text "] " ++ [.bytes bytes] ++ text "\n"
  | .label name => labelName name ++ text ":\n"
  | .instruction inst => text "  " ++ instructionPieces inst
  | .terminator term => text "  " ++ terminatorPieces term
  | .endFunction => text "}\n"
  | .blank => text "\n"

private def byteText (b : UInt8) : String :=
  let n := b.toNat
  if 32 ≤ n ∧ n < 127 ∧ n ≠ 34 ∧ n ≠ 92 then (Char.ofNat n).toString
  else
    let hex := Nat.toDigits 16 n
    "\\" ++ String.ofList ((if hex.length < 2 then ['0'] else []) ++ hex.map Char.toUpper)

/-- Encode a byte global inside a quoted LLVM data literal. -/
private def byteString (bytes : ByteArray) : String :=
  "c\"" ++ String.join (bytes.data.toList.map byteText) ++ "\""

/-- The text of a call before its arguments. -/
private def callHead (dst : Option Local) (result : TypeCode) (fn : Global) : Doc :=
  text "  " ++ (dst.toList.flatMap assign ++ (text "call " ++ typeCode result ++ text " " ++ global fn ++ text "("))

private theorem call_eq (dst : Option Local) (result : TypeCode) (fn : Global) :
    ∀ args, Item.pieces (.instruction (.call dst result fn args)) =
      callHead dst result fn ++ (callArgs args ++ text "\n")
  | [] => by
    have same : Item.pieces (.instruction (.call dst result fn [])) = item (.instruction (.call dst result fn [])) := by
      with_unfolding_all rfl
    simp only [same, item, instructionPieces, callPieces, callHead, List.append_assoc]
  | [a] => by
    have same : Item.pieces (.instruction (.call dst result fn [a])) = item (.instruction (.call dst result fn [a])) := by
      with_unfolding_all rfl
    simp only [same, item, instructionPieces, callPieces, callHead, List.append_assoc]
  | a :: b :: rest => by
    have shared : ∃ shown : Doc,
        Item.pieces (.instruction (.call dst result fn (b :: rest))) =
          text "  " ++ (dst.toList.flatMap assign ++ (text "call " ++ typeCode result ++ text " " ++ global fn ++
            text "(" ++ shown ++ text "\n")) ∧
        Item.pieces (.instruction (.call dst result fn (a :: b :: rest))) =
          text "  " ++ (dst.toList.flatMap assign ++ (text "call " ++ typeCode result ++ text " " ++ global fn ++
            text "(" ++ (typed a .comma ++ text " " ++ shown) ++ text "\n")) := by
      with_unfolding_all exact ⟨_, rfl, rfl⟩
    obtain ⟨shown, tail, whole⟩ := shared
    rw [call_eq dst result fn (b :: rest)] at tail
    simp only [callHead, List.append_assoc, List.append_cancel_left_eq, List.append_cancel_right_eq] at tail
    rw [whole, ← tail]
    simp only [callHead, callArgs, List.append_assoc]

private theorem item_eq (i : Item) : Item.pieces i = item i := by
  cases i with
  | instruction i =>
    cases i with
    | call dst result fn args =>
      rw [call_eq]
      simp only [callHead, item, instructionPieces, callPieces, List.append_assoc]
    | _ => with_unfolding_all rfl
  | terminator i => cases i <;> with_unfolding_all rfl
  | _ => with_unfolding_all rfl

private theorem render_prefix (p : NumberPrefix) (n : Nat) :
    Piece.render (.numbered p n) = prefixText p ++ decimal n := by cases p <;> with_unfolding_all rfl

private theorem render_bytes (b : ByteArray) : Piece.render (.bytes b) = byteString b := by with_unfolding_all rfl

private theorem render_end (fn : Global) : Piece.render (.functionEnd fn) = defineEnd fn := by
  cases fn <;> with_unfolding_all rfl

/-! ## The renderer is injective

Every item renders to one newline-terminated line (`Item.line_ends`), so a module's text splits into its
items' lines, and a line determines its item: its words end at the first character that no word
contains (`token`), and the keywords at fixed positions separate the item forms. Two item lists
with the same text are therefore equal (`render_injective`). -/

/-- The characters of a rendered document. -/
private def chars (doc : Doc) : List Char := doc.flatMap (·.render.toList)

private theorem chars_append (a b : Doc) : chars (a ++ b) = chars a ++ chars b := List.flatMap_append

private theorem chars_nil : chars [] = [] := rfl

/-- The characters of names, integer types and decimal numbers. -/
private def wordChar (c : Char) : Bool := c.isAlphanum || c == '_' || c == '.' || c == '%' || c == '@'

/-- The text ends, or its next character is in no word. -/
private def Ends (s : List Char) : Prop := s.head?.all (!wordChar ·) = true

/-- `f` renders values so that each is determined by any text it begins, when a word ends after it. -/
private def Determined {A : Type} (f : A → List Char) : Prop :=
  ∀ a b s t, Ends s → Ends t → f a ++ s = f b ++ t → a = b ∧ s = t

private theorem token : ∀ {a b s t : List Char}, a.all wordChar = true → b.all wordChar = true →
    Ends s → Ends t → a ++ s = b ++ t → a = b ∧ s = t
  | [], [], _, _, _, _, _, _, h => ⟨rfl, h⟩
  | [], y :: b, s, t, _, hb, hs, _, h => by
    have h : s = y :: b ++ t := h; subst h
    simp [Ends, List.all_cons] at hs hb
    rw [hb.1] at hs; cases hs
  | x :: a, [], s, t, ha, _, _, ht, h => by
    have h : x :: a ++ s = t := h; subst h
    simp [Ends, List.all_cons] at ht ha
    rw [ha.1] at ht; cases ht
  | x :: a, y :: b, s, t, ha, hb, hs, ht, h => by
    obtain ⟨rfl, tails⟩ := List.cons.inj h
    simp only [List.all_cons, Bool.and_eq_true] at ha hb
    obtain ⟨rfl, rfl⟩ := token ha.2 hb.2 hs ht tails
    exact ⟨rfl, rfl⟩

private theorem determined_of_word {A : Type} {f : A → List Char} (words : ∀ a, (f a).all wordChar = true)
    (injective : ∀ a b, f a = f b → a = b) : Determined f := fun a b _ _ hs ht h =>
  have ⟨same, rest⟩ := token (words a) (words b) hs ht h
  ⟨injective a b same, rest⟩

private theorem digit_word {c : Char} (h : c.isDigit = true) : wordChar c = true := by
  simp [wordChar, Char.isAlphanum, h]

private theorem decimal_toList (n : Nat) : (decimal n).toList = Nat.toDigits 10 n := by
  simp [decimal, Nat.toList_repr]

private theorem decimal_word (n : Nat) : (Nat.toDigits 10 n).all wordChar = true :=
  List.all_eq_true.mpr fun _ h => digit_word (Nat.isDigit_of_mem_toDigits (by decide) (by decide) h)

private theorem digits_injective {m n : Nat} (h : Nat.toDigits 10 m = Nat.toDigits 10 n) : m = n := by
  have := congrArg (fun l => Nat.ofDigitChars 10 l 0) h
  simpa only [Nat.ofDigitChars_ten_toDigits] using this

/-- A number's digits are not the empty list, and the first is a digit. -/
private theorem digits_cons (n : Nat) : ∃ c r, Nat.toDigits 10 n = c :: r ∧ c.isDigit = true := by
  cases h : Nat.toDigits 10 n with
  | nil => exact absurd h Nat.toDigits_ne_nil
  | cons c r => exact ⟨c, r, rfl, Nat.isDigit_of_mem_toDigits (by decide) (by decide) (h ▸ List.mem_cons_self)⟩

private theorem chars_text (s : String) (h) : chars (text s h) = s.toList := by
  simp [chars, text, Piece.render]

private theorem chars_numbered (p : NumberPrefix) (n : Nat) :
    chars (numbered p n) = (prefixText p).toList ++ Nat.toDigits 10 n := by
  simp [chars, numbered, render_prefix, decimal_toList]

private theorem toList_renderPieces (doc : Doc) : (renderPieces doc).toList = chars doc := by
  simp [renderPieces, chars, String.toList_join, List.flatMap_map]

private theorem digits_bits (w : Width) : Nat.toDigits 10 w.bits =
    match w with | .u8 => ['8'] | .u16 => ['1', '6'] | .u32 => ['3', '2'] | .u64 => ['6', '4'] := by
  cases w <;> decide

private theorem digits_one : Nat.toDigits 10 1 = ['1'] := by decide

private theorem type_determined : Determined fun ty => chars (typeCode ty) := by
  intro a b s t hs ht h
  cases a <;> cases b <;> (try cases ‹Width›) <;> (try cases ‹Width›) <;>
    simp [typeCode, chars_append, chars_text, chars_numbered, prefixText, digits_bits, digits_one] at h ⊢ <;>
    first | exact h | (subst h; simp [Ends, wordChar] at hs ht)

/-- A numbered name and a fixed name differ when the fixed one is not the prefix followed by a digit. -/
private theorem digits_ne {n : Nat} {c : Char} {r : List Char} (letter : c.isDigit = false) :
    Nat.toDigits 10 n ≠ c :: r := by
  intro same
  obtain ⟨d, _, shape, digit⟩ := digits_cons n
  rw [shape] at same
  obtain ⟨rfl, _⟩ := List.cons.inj same
  rw [letter] at digit; cases digit

private theorem digits_ne' {n : Nat} {c : Char} {r : List Char} (letter : c.isDigit = false) :
    c :: r ≠ Nat.toDigits 10 n := (digits_ne letter).symm

private theorem label_determined : Determined fun l => chars (labelName l) := by
  refine determined_of_word (fun l => ?_) fun a b h => ?_
  · cases l <;> simp [labelName, chars_text, chars_numbered, prefixText, decimal_word] <;> decide
  · cases a <;> cases b <;>
      simp [labelName, chars_text, chars_numbered, prefixText, digits_ne, digits_ne'] at h ⊢ <;>
      exact digits_injective h

private theorem local_determined : Determined fun l => chars (localName l) := by
  refine determined_of_word (fun l => ?_) fun a b h => ?_
  · cases l <;> simp [localName, chars_text, chars_numbered, prefixText, decimal_word] <;> decide
  · cases a <;> cases b <;>
      simp [localName, chars_text, chars_numbered, prefixText, digits_ne, digits_ne'] at h ⊢ <;>
      exact digits_injective h

private theorem global_determined : Determined fun g => chars (global g) := by
  refine determined_of_word (fun l => ?_) fun a b h => ?_
  · cases l with
    | overflow op ty => cases op <;> cases ty <;> decide
    | site n => simp [global, chars_numbered, prefixText, decimal_word]; decide
    | _ => decide
  · cases a with
    | overflow op ty =>
      cases b with
      | overflow op' ty' =>
        cases op <;> cases op' <;> cases ty <;> cases ty' <;> first | rfl | (exfalso; revert h; decide)
      | site n => cases ty <;> simp [global, chars_append, chars_text, chars_numbered, prefixText, IntTy.signed] at h
      | _ => cases op <;> cases ty <;> (exfalso; revert h; decide)
    | site n =>
      cases b with
      | overflow op ty => cases ty <;> simp [global, chars_append, chars_text, chars_numbered, prefixText, IntTy.signed] at h
      | site m =>
        simp [global, chars_numbered, prefixText] at h
        rw [digits_injective h]
      | _ => simp [global, chars_text, chars_numbered, prefixText] at h
    | _ =>
      cases b with
      | overflow op ty => cases op <;> cases ty <;> (exfalso; revert h; decide)
      | site n => simp [global, chars_text, chars_numbered, prefixText] at h
      | _ => first | rfl | (exfalso; revert h; decide)

/-- `f` renders values so that each is determined by any text it begins. -/
private def Closed {A : Type} (f : A → List Char) : Prop :=
  ∀ a b s t, f a ++ s = f b ++ t → a = b ∧ s = t

private theorem ends_separator (after : Separator) (s : List Char) : Ends (after.char :: s) := by
  cases after <;> simp [Ends, Separator.char, wordChar]

private theorem decimal_determined : Determined fun n => Nat.toDigits 10 n :=
  determined_of_word decimal_word fun _ _ => digits_injective

private theorem chars_framed (body : Doc) (after : Separator) :
    chars (framed body after) = ' ' :: (chars body ++ [after.char]) := by
  simp [framed, chars, text, Piece.render]

private theorem chars_imm (v : Immediate) (after : Separator) :
    chars (imm v after) = ' ' :: (Nat.toDigits 10 v.value ++ [after.char]) := by
  simp [imm, chars, Piece.render, Immediate.token, decimal_toList, Opening.char]

private theorem local_head (l : Local) : ∃ r, chars (localName l) = '%' :: r := by
  cases l <;> simp [localName, chars_text, chars_numbered, prefixText]

private theorem global_head (g : Global) : ∃ r, chars (global g) = '@' :: r := by
  cases g <;> simp [global, chars_append, chars_text, chars_numbered, prefixText]

/-- The word of an argument. -/
private def argWord : Argument → List Char
  | .local name => chars (localName name)
  | .global name => chars (global name)
  | .immediate v => Nat.toDigits 10 v.value

private theorem chars_arg (a : Argument) (after : Separator) :
    chars (arg a after) = ' ' :: (argWord a ++ [after.char]) := by
  cases a <;> simp [arg, argWord, chars_framed, chars_imm]

private theorem argWord_determined : Determined argWord := by
  intro a b s t hs ht h
  cases a with
  | «local» l =>
    obtain ⟨_, shape⟩ := local_head l
    cases b with
    | «local» m => exact (local_determined _ _ _ _ hs ht h).imp (congrArg _) id
    | global g => obtain ⟨_, shape'⟩ := global_head g; simp [argWord, shape, shape'] at h
    | immediate v =>
      obtain ⟨c, _, digits, digit⟩ := digits_cons v.value
      simp only [argWord, shape, digits, List.cons_append, List.cons.injEq] at h
      obtain ⟨rfl, _⟩ := h; cases digit
  | global g =>
    obtain ⟨_, shape⟩ := global_head g
    cases b with
    | «local» m => obtain ⟨_, shape'⟩ := local_head m; simp [argWord, shape, shape'] at h
    | global g' => exact (global_determined _ _ _ _ hs ht h).imp (congrArg _) id
    | immediate v =>
      obtain ⟨c, _, digits, digit⟩ := digits_cons v.value
      simp only [argWord, shape, digits, List.cons_append, List.cons.injEq] at h
      obtain ⟨rfl, _⟩ := h; cases digit
  | immediate v =>
    obtain ⟨c, _, digits, digit⟩ := digits_cons v.value
    cases b with
    | «local» m =>
      obtain ⟨_, shape'⟩ := local_head m
      simp only [argWord, shape', digits, List.cons_append, List.cons.injEq] at h
      obtain ⟨rfl, _⟩ := h; cases digit
    | global g =>
      obtain ⟨_, shape'⟩ := global_head g
      simp only [argWord, shape', digits, List.cons_append, List.cons.injEq] at h
      obtain ⟨rfl, _⟩ := h; cases digit
    | immediate w =>
      obtain ⟨same, rest⟩ := decimal_determined _ _ _ _ hs ht h
      cases v; cases w
      exact ⟨congrArg (fun n => Argument.immediate ⟨n⟩) same, rest⟩

/-- An argument and the separator after it are read together. -/
private theorem arg_read {a b : Argument} {after after' : Separator} {s t : List Char}
    (h : chars (arg a after) ++ s = chars (arg b after') ++ t) : a = b ∧ after.char :: s = after'.char :: t := by
  simp only [chars_arg, List.cons_append, List.append_assoc, List.nil_append] at h
  exact argWord_determined _ _ _ _ (ends_separator _ _) (ends_separator _ _) (List.cons.inj h).2

private theorem arg_closed (after : Separator) : Closed fun a => chars (arg a after) := fun _ _ _ _ h =>
  (arg_read h).imp id fun rest => (List.cons.inj rest).2

private theorem imm_closed (after : Separator) : Closed fun v => chars (imm v after) := fun _ _ _ _ h =>
  (arg_closed after (.immediate _) (.immediate _) _ _ h).imp Argument.immediate.inj id

private theorem ends_arg (a : Argument) (after : Separator) (s : List Char) : Ends (chars (arg a after) ++ s) := by
  simp [chars_arg, Ends, wordChar]

private theorem typed_read {a b : TypedArgument} {after after' : Separator} {s t : List Char}
    (h : chars (typed a after) ++ s = chars (typed b after') ++ t) : a = b ∧ after.char :: s = after'.char :: t := by
  obtain ⟨ty, a⟩ := a
  obtain ⟨ty', b⟩ := b
  simp only [typed, chars_append, List.append_assoc] at h
  obtain ⟨rfl, rest⟩ := type_determined _ _ _ _ (ends_arg a after s) (ends_arg b after' t) h
  exact (arg_read rest).imp (congrArg _) id

private theorem typed_closed (after : Separator) : Closed fun a => chars (typed a after) := fun _ _ _ _ h =>
  (typed_read h).imp id fun rest => (List.cons.inj rest).2

private theorem type_head (ty : TypeCode) : ∃ c r, chars (typeCode ty) = c :: r ∧ c ≠ ')' ∧ c ≠ ' ' := by
  cases ty <;> simp [typeCode, chars_append, chars_text, chars_numbered, prefixText]

private theorem callArgs_closed : Closed fun args => chars (callArgs args) := by
  intro as
  induction as with
  | nil =>
    intro bs s t h
    cases bs with
    | nil => exact ⟨rfl, List.append_cancel_left h⟩
    | cons b rest =>
      obtain ⟨c, r, shape, notParen, _⟩ := type_head b.1
      cases rest <;> simp [callArgs, typed, chars_append, chars_text, shape] at h <;> exact absurd h.1.symm notParen
  | cons a as ih =>
    intro bs s t h
    cases bs with
    | nil =>
      obtain ⟨c, r, shape, notParen, _⟩ := type_head a.1
      cases as <;> simp [callArgs, typed, chars_append, chars_text, shape] at h <;> exact absurd h.1 notParen
    | cons b bs =>
      cases as with
      | nil =>
        cases bs with
        | nil =>
          obtain ⟨rfl, rest⟩ := typed_closed .closeParen _ _ _ _ h
          exact ⟨rfl, rest⟩
        | cons b' bs =>
          simp only [callArgs, chars_append, List.append_assoc] at h
          cases (List.cons.inj (typed_read h).2).1
      | cons a' as =>
        cases bs with
        | nil =>
          simp only [callArgs, chars_append, List.append_assoc] at h
          cases (List.cons.inj (typed_read h).2).1
        | cons b' bs =>
          simp only [callArgs, chars_append, List.append_assoc] at h
          obtain ⟨rfl, rest⟩ := typed_closed .comma _ _ _ _ h
          obtain ⟨same, rest⟩ := ih (b' :: bs) s t (List.append_cancel_left rest)
          exact ⟨by rw [same], rest⟩

/-- A comma-separated list and the character that closes it are read together, when that character begins
no element, no word and no separator. -/
private theorem separated_closed {A : Type} {f : A → Doc} (determined : Determined fun a => chars (f a))
    {close : Char} (ends : wordChar close = false) (other : close ≠ ',')
    (starts : ∀ a, ∃ c r, chars (f a) = c :: r ∧ c ≠ close) :
    Closed fun as => chars (commaSeparated f as) ++ [close] := by
  have tail : ∀ (as : List A) (s : List Char), Ends (as.flatMap (fun a => ',' :: ' ' :: chars (f a)) ++ close :: s) := by
    intro as s
    cases as <;> simp [Ends, ends]
    decide
  have flat : ∀ (a : A) as, chars (commaSeparated f (a :: as)) =
      chars (f a) ++ as.flatMap fun a => ',' :: ' ' :: chars (f a) := by
    intro a as
    induction as generalizing a with
    | nil => simp [commaSeparated, chars]
    | cons b as ih =>
      have step : commaSeparated f (a :: b :: as) = f a ++ (text ", " ++ commaSeparated f (b :: as)) := by
        simp [commaSeparated, List.intercalate]
      rw [step, chars_append, chars_append, ih, chars_text]
      simp
  have rest : ∀ (as bs : List A) (s t : List Char),
      as.flatMap (fun a => ',' :: ' ' :: chars (f a)) ++ close :: s =
        bs.flatMap (fun a => ',' :: ' ' :: chars (f a)) ++ close :: t → as = bs ∧ s = t := by
    intro as
    induction as with
    | nil =>
      intro bs s t h
      cases bs with
      | nil => exact ⟨rfl, (List.cons.inj h).2⟩
      | cons => exact absurd (List.cons.inj h).1 other
    | cons a as ih =>
      intro bs s t h
      cases bs with
      | nil => exact absurd (List.cons.inj h).1.symm other
      | cons b bs =>
        simp only [List.flatMap_cons, List.cons_append, List.append_assoc, List.cons.injEq, true_and] at h
        obtain ⟨rfl, after⟩ := determined _ _ _ _ (tail as s) (tail bs t) h
        obtain ⟨rfl, rfl⟩ := ih bs s t after
        exact ⟨rfl, rfl⟩
  intro as bs s t h
  simp only [List.append_assoc, List.cons_append, List.nil_append] at h
  cases as with
  | nil =>
    cases bs with
    | nil => exact ⟨rfl, (List.cons.inj h).2⟩
    | cons b bs =>
      obtain ⟨c, r, shape, differ⟩ := starts b
      rw [flat, shape] at h
      exact absurd (List.cons.inj h).1.symm differ
  | cons a as =>
    cases bs with
    | nil =>
      obtain ⟨c, r, shape, differ⟩ := starts a
      rw [flat, shape] at h
      exact absurd (List.cons.inj h).1 differ
    | cons b bs =>
      rw [flat, flat, List.append_assoc, List.append_assoc] at h
      obtain ⟨rfl, after⟩ := determined _ _ _ _ (tail as s) (tail bs t) h
      obtain ⟨rfl, rfl⟩ := rest as bs s t after
      exact ⟨rfl, rfl⟩

private theorem phiArm_closed : Closed fun arm => chars (phiArmPieces arm) := by
  rintro ⟨a, l⟩ ⟨b, m⟩ s t h
  simp only [phiArmPieces, chars_append, chars_text, List.append_assoc] at h
  obtain ⟨rfl, afterArg⟩ := arg_closed .comma _ _ _ _ (List.append_cancel_left h)
  obtain ⟨rfl, rest⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar]) (by simp [Ends, wordChar])
    (List.append_cancel_left afterArg)
  exact ⟨rfl, List.append_cancel_left rest⟩

private theorem parameter_determined : Determined fun a => chars (parameterPieces a) := by
  rintro ⟨ty, l⟩ ⟨ty', m⟩ s t hs ht h
  simp only [parameterPieces, chars_append, chars_text, List.append_assoc] at h
  obtain ⟨rfl, afterType⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar]) (by simp [Ends, wordChar]) h
  obtain ⟨rfl, rest⟩ := local_determined _ _ _ _ hs ht (List.append_cancel_left afterType)
  exact ⟨rfl, rest⟩

/-- An instruction's destination. -/
private def destination : Instruction → Option Local
  | .bin dst .. | .convert dst .. | .extract dst .. | .phi dst .. | .compare dst .. | .gep dst .. => some dst
  | .call dst .. => dst

/-- An instruction's text after its destination. -/
private def computation : Instruction → Doc
  | .bin _ op ty lhs rhs => arithmetic op ++ text " " ++ typeCode ty ++ arg lhs .comma ++ arg rhs .newline
  | .convert _ op source target =>
    conversion op ++ text " " ++ typed source .space ++ text "to " ++ typeCode target ++ text "\n"
  | .call _ result fn args => callPieces result fn args
  | .extract _ ty aggregate index =>
    text "extractvalue " ++ typeCode ty ++ arg (.local aggregate) .comma ++ imm (.natural index) .newline
  | .phi _ ty arms => text "phi " ++ typeCode ty ++ text " " ++ commaSeparated phiArmPieces arms ++ text "\n"
  | .compare _ op ty lhs rhs =>
    text "icmp " ++ comparison op ++ text " " ++ typeCode ty ++ arg lhs .comma ++ arg rhs .newline
  | .gep _ element base offset =>
    text "getelementptr " ++ typeCode element ++ text ", " ++ typed base .comma ++ text " " ++ typed offset .newline

private theorem instruction_parts (i : Instruction) :
    instructionPieces i = (destination i).toList.flatMap assign ++ computation i := by
  cases i <;> simp [instructionPieces, destination, computation]

private theorem phiArms_closed : Closed fun arms => chars (commaSeparated phiArmPieces arms) ++ ['\n'] :=
  separated_closed (fun a b s t _ _ h => phiArm_closed a b s t h) (by decide) (by decide)
    fun _ => by simp [phiArmPieces, chars_append, chars_text]

private theorem newline : "\n".toList = ['\n'] := by decide

/-- The computations with the same destination. -/
private theorem computation_closed {i j : Instruction} {s t : List Char} (same : destination i = destination j)
    (h : chars (computation i) ++ s = chars (computation j) ++ t) : i = j ∧ s = t := by
  cases i <;> cases j
  case bin.bin dst op ty lhs rhs dst' op' ty' lhs' rhs' =>
    cases same
    simp only [computation, chars_append, List.append_assoc] at h
    have ops : op = op' ∧ chars (text " ") ++ (chars (typeCode ty) ++ (chars (arg lhs .comma) ++ (chars (arg rhs .newline) ++ s))) =
        chars (text " ") ++ (chars (typeCode ty') ++ (chars (arg lhs' .comma) ++ (chars (arg rhs' .newline) ++ t))) := by
      cases op <;> cases op' <;> simp [arithmetic, chars_text] at h ⊢ <;> exact h
    obtain ⟨rfl, h₁⟩ := ops
    obtain ⟨rfl, h₂⟩ := type_determined _ _ _ _ (ends_arg ..) (ends_arg ..) (List.append_cancel_left h₁)
    obtain ⟨rfl, h₃⟩ := arg_closed .comma _ _ _ _ h₂
    obtain ⟨rfl, rest⟩ := arg_closed .newline _ _ _ _ h₃
    exact ⟨rfl, rest⟩
  case convert.convert dst op source target dst' op' source' target' =>
    cases same
    simp only [computation, chars_append, List.append_assoc] at h
    have ops : op = op' ∧ chars (text " ") ++ (chars (typed source .space) ++ (chars (text "to ") ++ (chars (typeCode target) ++ (chars (text "\n") ++ s)))) =
        chars (text " ") ++ (chars (typed source' .space) ++ (chars (text "to ") ++ (chars (typeCode target') ++ (chars (text "\n") ++ t)))) := by
      cases op <;> cases op' <;> simp [conversion, chars_text] at h ⊢ <;> exact h
    obtain ⟨rfl, h₁⟩ := ops
    obtain ⟨rfl, h₂⟩ := typed_closed .space _ _ _ _ (List.append_cancel_left h₁)
    obtain ⟨rfl, h₃⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₂)
    exact ⟨rfl, List.append_cancel_left h₃⟩
  case call.call dst result fn args dst' result' fn' args' =>
    obtain rfl : dst = dst' := same
    simp only [computation, callPieces, chars_append, List.append_assoc] at h
    obtain ⟨rfl, h₁⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h)
    obtain ⟨rfl, h₂⟩ := global_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₁)
    obtain ⟨rfl, h₃⟩ := callArgs_closed _ _ _ _ (List.append_cancel_left h₂)
    exact ⟨rfl, List.append_cancel_left h₃⟩
  case extract.extract dst ty aggregate index dst' ty' aggregate' index' =>
    cases same
    simp only [computation, chars_append, List.append_assoc] at h
    obtain ⟨rfl, h₁⟩ := type_determined _ _ _ _ (ends_arg ..) (ends_arg ..) (List.append_cancel_left h)
    obtain ⟨locals, h₂⟩ := arg_closed .comma _ _ _ _ h₁
    obtain ⟨indices, rest⟩ := imm_closed .newline _ _ _ _ h₂
    cases locals; cases indices
    exact ⟨rfl, rest⟩
  case phi.phi dst ty arms dst' ty' arms' =>
    cases same
    simp only [computation, chars_append, List.append_assoc] at h
    obtain ⟨rfl, h₁⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h)
    obtain ⟨rfl, rest⟩ := phiArms_closed arms arms' s t (by
      simpa only [chars_text, newline, List.append_assoc] using List.append_cancel_left h₁)
    exact ⟨rfl, rest⟩
  case compare.compare dst op ty lhs rhs dst' op' ty' lhs' rhs' =>
    cases same
    simp only [computation, chars_append, List.append_assoc] at h
    have h := List.append_cancel_left h
    have ops : op = op' ∧ chars (text " ") ++ (chars (typeCode ty) ++ (chars (arg lhs .comma) ++ (chars (arg rhs .newline) ++ s))) =
        chars (text " ") ++ (chars (typeCode ty') ++ (chars (arg lhs' .comma) ++ (chars (arg rhs' .newline) ++ t))) := by
      cases op <;> cases op' <;> simp [comparison, chars_text] at h ⊢ <;> exact h
    obtain ⟨rfl, h₁⟩ := ops
    obtain ⟨rfl, h₂⟩ := type_determined _ _ _ _ (ends_arg ..) (ends_arg ..) (List.append_cancel_left h₁)
    obtain ⟨rfl, h₃⟩ := arg_closed .comma _ _ _ _ h₂
    obtain ⟨rfl, rest⟩ := arg_closed .newline _ _ _ _ h₃
    exact ⟨rfl, rest⟩
  case gep.gep dst element base offset dst' element' base' offset' =>
    cases same
    simp only [computation, chars_append, List.append_assoc] at h
    obtain ⟨rfl, h₁⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h)
    obtain ⟨rfl, h₂⟩ := typed_closed .comma _ _ _ _ (List.append_cancel_left h₁)
    obtain ⟨rfl, rest⟩ := typed_closed .newline _ _ _ _ (List.append_cancel_left h₂)
    exact ⟨rfl, rest⟩
  all_goals
    exfalso
    simp only [computation, callPieces, chars_append, chars_text, List.append_assoc] at h
    first
    | simp at h; done
    | (cases ‹Arithmetic› <;> simp [arithmetic, chars_text] at h; done)
    | (cases ‹Conversion› <;> simp [conversion, chars_text] at h; done)
    | (cases ‹Arithmetic› <;> cases ‹Conversion› <;> simp [arithmetic, conversion, chars_text] at h; done)

private theorem computation_head (i : Instruction) : ∃ c r, chars (computation i) = c :: r ∧ c ≠ '%' := by
  cases i with
  | bin _ op => cases op <;> simp [computation, chars_append, chars_text, arithmetic]
  | convert _ op => cases op <;> simp [computation, chars_append, chars_text, conversion]
  | _ => simp [computation, callPieces, chars_append, chars_text]

private theorem instruction_closed : Closed fun i => chars (instructionPieces i) := by
  intro i j s t h
  simp only [instruction_parts, chars_append, List.append_assoc] at h
  have assigned (d : Local) : chars ((some d).toList.flatMap assign) = chars (localName d) ++ " = ".toList := by
    simp [assign, chars_append, chars_text]
  obtain ⟨c, r, shape, notLocal⟩ := computation_head i
  obtain ⟨c', r', shape', notLocal'⟩ := computation_head j
  cases di : destination i with
  | none =>
    cases dj : destination j with
    | none =>
      rw [di, dj] at h
      exact computation_closed (di.trans dj.symm) h
    | some d' =>
      obtain ⟨_, head⟩ := local_head d'
      rw [di, dj, assigned, head, shape] at h
      exact absurd (List.cons.inj h).1 notLocal
  | some d =>
    obtain ⟨_, head⟩ := local_head d
    cases dj : destination j with
    | none =>
      rw [di, dj, assigned, head, shape'] at h
      exact absurd (List.cons.inj h).1.symm notLocal'
    | some d' =>
      rw [di, dj, assigned, assigned, List.append_assoc, List.append_assoc] at h
      obtain ⟨rfl, rest⟩ := local_determined _ _ _ _ (by simp [Ends, wordChar]) (by simp [Ends, wordChar]) h
      exact computation_closed (di.trans dj.symm) (List.append_cancel_left rest)

private theorem case_closed (ty : Width) : Closed fun entry => chars (switchCasePieces ty entry) ++ [' '] := by
  rintro ⟨v, l⟩ ⟨v', l'⟩ s t h
  simp only [switchCasePieces, chars_append, chars_text, List.append_assoc] at h
  obtain ⟨same, h₁⟩ := typed_closed .comma _ _ _ _ h
  cases same
  obtain ⟨rfl, h₂⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar]) (by simp [Ends, wordChar])
    (List.append_cancel_left h₁)
  exact ⟨rfl, List.append_cancel_left h₂⟩

private theorem cases_closed (ty : Width) : ∀ {as bs : List (Immediate × Label)} {s t : List Char},
    chars (as.flatMap fun entry => text " " ++ switchCasePieces ty entry) ++ (" ]\n".toList ++ s) =
      chars (bs.flatMap fun entry => text " " ++ switchCasePieces ty entry) ++ (" ]\n".toList ++ t) → as = bs ∧ s = t := by
  have next : ∀ (as : List (Immediate × Label)) (s : List Char), ∃ r,
      chars (as.flatMap fun entry => text " " ++ switchCasePieces ty entry) ++ (" ]\n".toList ++ s) = ' ' :: r := by
    intro as s
    cases as <;> simp [chars_append, chars_text, chars_nil]
  have head : ∀ entry, ∃ r, chars (switchCasePieces ty entry) = 'i' :: r := by
    intro entry
    simp [switchCasePieces, typed, typeCode, chars_append, chars_numbered, prefixText]
  intro as
  induction as with
  | nil =>
    intro bs s t h
    cases bs with
    | nil => exact ⟨rfl, List.append_cancel_left (List.append_cancel_left h)⟩
    | cons b bs =>
      obtain ⟨_, shape⟩ := head b
      simp [chars_append, chars_text, chars_nil, shape] at h
  | cons a as ih =>
    intro bs s t h
    cases bs with
    | nil =>
      obtain ⟨_, shape⟩ := head a
      simp [chars_append, chars_text, chars_nil, shape] at h
    | cons b bs =>
      simp only [List.flatMap_cons, chars_append, List.append_assoc] at h
      have h₁ := List.append_cancel_left h
      obtain ⟨r, after⟩ := next as s
      obtain ⟨r', after'⟩ := next bs t
      rw [after, after'] at h₁
      obtain ⟨rfl, rest⟩ := case_closed ty a b r r' (by simpa using h₁)
      obtain ⟨rfl, same⟩ := ih (bs := bs) (s := s) (t := t) (by rw [after, after', rest])
      exact ⟨rfl, same⟩

private theorem typed_void {a : TypedArgument} {s t : List Char} :
    chars (typed a .newline) ++ s ≠ "void\n".toList ++ t := by
  obtain ⟨ty, a⟩ := a
  intro h
  simp only [typed, chars_append, List.append_assoc] at h
  have shape : "void\n".toList ++ t = chars (typeCode .void) ++ ('\n' :: t) := by simp [typeCode, chars_text]
  rw [shape] at h
  obtain ⟨_, rest⟩ := type_determined _ _ _ _ (ends_arg ..) (by simp [Ends, wordChar]) h
  simp [chars_arg] at rest

private theorem terminator_closed : Closed fun i => chars (terminatorPieces i) := by
  intro i j s t h
  cases i <;> cases j <;> simp only [terminatorPieces, chars_append, List.append_assoc] at h
  case ret.ret a b =>
    obtain ⟨rfl, rest⟩ := typed_closed .newline _ _ _ _ (List.append_cancel_left h)
    exact ⟨rfl, rest⟩
  case ret.retVoid a => exact (typed_void (a := a) (s := s) (t := t) (by simpa [chars_text] using h)).elim
  case retVoid.ret a => exact (typed_void (a := a) (s := t) (t := s) (by simpa [chars_text] using h.symm)).elim
  case retVoid.retVoid => exact ⟨rfl, List.append_cancel_left h⟩
  case branch.branch l m =>
    obtain ⟨rfl, rest⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h)
    exact ⟨rfl, List.append_cancel_left rest⟩
  case cond.cond f y n f' y' n' =>
    obtain ⟨same, h₁⟩ := arg_closed .comma _ _ _ _ (List.append_cancel_left (List.append_cancel_left h))
    cases same
    obtain ⟨rfl, h₂⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₁)
    obtain ⟨rfl, rest⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₂)
    exact ⟨rfl, List.append_cancel_left rest⟩
  case switch.switch ty v l cs ty' v' l' cs' =>
    obtain ⟨types, h₁⟩ := type_determined _ _ _ _ (ends_arg ..) (ends_arg ..) (List.append_cancel_left h)
    cases types
    obtain ⟨same, h₂⟩ := arg_closed .comma _ _ _ _ h₁
    cases same
    obtain ⟨rfl, h₃⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₂)
    obtain ⟨rfl, rest⟩ := cases_closed ty (by simpa only [chars_text] using List.append_cancel_left h₃)
    exact ⟨rfl, rest⟩
  case unreachable.unreachable => exact ⟨rfl, List.append_cancel_left h⟩
  all_goals
    exfalso
    simp [chars_text, typeCode, chars_numbered, prefixText] at h

/-! ### Byte data -/

/-- The value of an uppercase hexadecimal digit. -/
private def hexValue (c : Char) : Nat := if c.isDigit then c.toNat - 48 else c.toNat - 55

/-- The byte a rendered byte text stands for. -/
private def byteValue : List Char → Nat
  | [c] => c.toNat
  | [_, high, low] => 16 * hexValue high + hexValue low
  | _ => 0

/-- A byte renders to one character, neither a quote nor a backslash, or to a backslash and two
digits; either text gives the byte back. -/
private theorem byteText_shape : ∀ b : Fin 256,
    let shown := (byteText (UInt8.ofNat b)).toList
    byteValue shown = b ∧ shown.head? ≠ some '"' ∧
      (shown.length = 1 ∧ shown.head? ≠ some '\\' ∨ shown.length = 3 ∧ shown.head? = some '\\') := by
  decide +kernel

private theorem byteText_spec (b : UInt8) :
    let shown := (byteText b).toList
    byteValue shown = b.toNat ∧ shown.head? ≠ some '"' ∧
      (shown.length = 1 ∧ shown.head? ≠ some '\\' ∨ shown.length = 3 ∧ shown.head? = some '\\') := by
  simpa using byteText_shape ⟨b.toNat, b.toNat_lt⟩

private theorem byteText_closed : Closed fun b => (byteText b).toList := by
  intro b c s t h
  obtain ⟨value, _, form⟩ := byteText_spec b
  obtain ⟨value', _, form'⟩ := byteText_spec c
  dsimp only at *
  have lengths : (byteText b).toList.length = (byteText c).toList.length := by
    generalize (byteText b).toList = x at *
    generalize (byteText c).toList = y at *
    rcases form with ⟨one, plain⟩ | ⟨three, escaped⟩ <;> rcases form' with ⟨one', plain'⟩ | ⟨three', escaped'⟩
    · rw [one, one']
    · cases x with
      | nil => cases one
      | cons a x =>
        cases y with
        | nil => cases three'
        | cons a' y => exact (plain ((congrArg some (List.cons.inj h).1).trans escaped')).elim
    · cases x with
      | nil => cases three
      | cons a x =>
        cases y with
        | nil => cases one'
        | cons a' y => exact (plain' ((congrArg some (List.cons.inj h).1.symm).trans escaped)).elim
    · rw [three, three']
  obtain ⟨same, rest⟩ := List.append_inj h lengths
  exact ⟨UInt8.toNat_inj.mp (by rw [← value, ← value', same]), rest⟩

private theorem bytes_read : ∀ {as bs : List UInt8} {s t : List Char},
    as.flatMap (fun b => (byteText b).toList) ++ '"' :: s = bs.flatMap (fun b => (byteText b).toList) ++ '"' :: t →
      as = bs ∧ s = t := by
  have head : ∀ (b : UInt8) (r r' : List Char), (byteText b).toList ++ r ≠ '"' :: r' := by
    intro b r r' h
    obtain ⟨_, notQuote, form⟩ := byteText_spec b
    cases shown : (byteText b).toList with
    | nil => simp [shown] at form
    | cons c rest =>
      rw [shown] at h notQuote
      exact notQuote (congrArg some (List.cons.inj h).1)
  intro as
  induction as with
  | nil =>
    intro bs s t h
    cases bs with
    | nil => exact ⟨rfl, (List.cons.inj h).2⟩
    | cons b bs =>
      rw [List.flatMap_cons, List.append_assoc] at h
      exact (head b _ _ h.symm).elim
  | cons a as ih =>
    intro bs s t h
    cases bs with
    | nil =>
      rw [List.flatMap_cons, List.append_assoc] at h
      exact (head a _ _ h).elim
    | cons b bs =>
      rw [List.flatMap_cons, List.flatMap_cons, List.append_assoc, List.append_assoc] at h
      obtain ⟨rfl, rest⟩ := byteText_closed _ _ _ _ h
      obtain ⟨rfl, same⟩ := ih rest
      exact ⟨rfl, same⟩

private theorem chars_bytes (data : ByteArray) :
    chars [.bytes data] = 'c' :: '"' :: (data.data.toList.flatMap (fun b => (byteText b).toList) ++ ['"']) := by
  simp [chars, render_bytes, byteString, String.toList_append, String.toList_join, List.flatMap_map]

/-! ### Items -/

private theorem chars_end (fn : Global) : ∃ r, chars [.functionEnd fn] = ')' :: r := by
  cases fn <;> simp [chars, render_end, defineEnd, defineEndTail]

private theorem type_ne_internal {ty : TypeCode} {s t : List Char} :
    chars (typeCode ty) ++ s ≠ chars (text "internal ") ++ t := by
  intro h
  cases ty <;> (try cases ‹Width›) <;>
    simp [typeCode, chars_append, chars_text, chars_numbered, prefixText, digits_bits, digits_one] at h

private theorem parameters_closed : Closed fun args => chars (commaSeparated parameterPieces args) ++ [')'] :=
  separated_closed parameter_determined (by decide) (by decide) fun ⟨ty, l⟩ => by
    obtain ⟨c, r, shape, other, _⟩ := type_head ty
    exact ⟨c, _, by simp [parameterPieces, chars_append, shape]; rfl, other⟩

private theorem types_closed : Closed fun args => chars (commaSeparated typeCode args) ++ [')'] :=
  separated_closed type_determined (by decide) (by decide) fun ty =>
    have ⟨c, r, shape, other, _⟩ := type_head ty
    ⟨c, r, shape, other⟩

private theorem label_head (l : Label) : ∃ c r, chars (labelName l) = c :: r ∧ c ≠ 'd' ∧ c ≠ ' ' ∧ c ≠ '@' ∧ c ≠ '}' ∧ c ≠ '\n' := by
  cases l <;> simp [labelName, chars_text, chars_numbered, prefixText]

private theorem terminator_head (i : Terminator) : ∃ c r, chars (terminatorPieces i) = c :: r ∧ c ≠ '%' ∧ c ≠ 'c' := by
  cases i <;> simp [terminatorPieces, chars_append, chars_text]

private theorem instruction_head (i : Instruction) : ∃ c r, chars (instructionPieces i) = c :: r ∧ (c = '%' ∨ c = 'c') := by
  rw [instruction_parts]
  cases i with
  | call dst =>
    cases dst with
    | none => simp [destination, computation, callPieces, chars_append, chars_text]
    | some d => obtain ⟨_, shape⟩ := local_head d; simp [destination, assign, chars_append, shape]
  | bin d | convert d | extract d | phi d | compare d | gep d =>
    obtain ⟨_, shape⟩ := local_head d
    simp [destination, assign, chars_append, shape]

private theorem constant_head (name : Global) (bytes : ByteArray) : ∃ r, chars (item (.constant name bytes)) = '@' :: r := by
  obtain ⟨_, shape⟩ := global_head name
  simp [item, chars_append, shape]

private theorem item_closed : Closed fun i => chars (item i) := by
  intro i j s t h
  cases i <;> cases j
  case declare.declare result fn args result' fn' args' =>
    simp only [item, chars_append, List.append_assoc] at h
    obtain ⟨rfl, h₁⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h)
    obtain ⟨rfl, h₂⟩ := global_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₁)
    obtain ⟨rfl, rest⟩ := types_closed args args' ('\n' :: s) ('\n' :: t) (by
      simpa [chars_text] using List.append_cancel_left h₂)
    exact ⟨rfl, (List.cons.inj rest).2⟩
  case define.define internal result fn args internal' result' fn' args' =>
    simp only [item, chars_append, List.append_assoc] at h
    have h := List.append_cancel_left h
    have flags : internal = internal' ∧
        chars (typeCode result) ++ (chars (text " ") ++ (chars (global fn) ++ (chars (text "(") ++
          (chars (commaSeparated parameterPieces args) ++ (chars [.functionEnd fn] ++ s))))) =
        chars (typeCode result') ++ (chars (text " ") ++ (chars (global fn') ++ (chars (text "(") ++
          (chars (commaSeparated parameterPieces args') ++ (chars [.functionEnd fn'] ++ t))))) := by
      cases internal <;> cases internal'
      · exact ⟨rfl, h⟩
      · exact (type_ne_internal h).elim
      · exact (type_ne_internal h.symm).elim
      · exact ⟨rfl, List.append_cancel_left h⟩
    obtain ⟨rfl, h₀⟩ := flags
    obtain ⟨rfl, h₁⟩ := type_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text]) h₀
    obtain ⟨rfl, h₂⟩ := global_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text])
      (List.append_cancel_left h₁)
    obtain ⟨r, shape⟩ := chars_end fn
    rw [shape] at h₂
    obtain ⟨rfl, rest⟩ := parameters_closed args args' (r ++ s) (r ++ t) (by simpa using List.append_cancel_left h₂)
    exact ⟨rfl, List.append_cancel_left rest⟩
  case constant.constant name bytes name' bytes' =>
    simp only [item, chars_append, List.append_assoc] at h
    obtain ⟨rfl, h₁⟩ := global_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text]) h
    have size (b : ByteArray) : chars [.immediate (.natural b.size) .bracket .space] = '[' :: (Nat.toDigits 10 b.size ++ [' ']) := by
      simp [chars, Piece.render, Immediate.token, decimal_toList, Opening.char, Separator.char, Immediate.natural]
    have h₂ := List.append_cancel_left h₁
    rw [size, size] at h₂
    simp only [List.cons_append, List.append_assoc, List.nil_append] at h₂
    obtain ⟨_, h₃⟩ := decimal_determined _ _ _ _ (by simp [Ends, wordChar]) (by simp [Ends, wordChar]) (List.cons.inj h₂).2
    have h₄ := List.append_cancel_left (List.append_cancel_left (List.append_cancel_left (List.cons.inj h₃).2))
    rw [chars_bytes, chars_bytes] at h₄
    obtain ⟨same, rest⟩ := bytes_read (as := bytes.data.toList) (bs := bytes'.data.toList)
      (by simpa using h₄)
    exact ⟨by rw [ByteArray.ext (Array.toList_inj.mp same)], List.append_cancel_left rest⟩
  case label.label l m =>
    simp only [item, chars_append, List.append_assoc] at h
    obtain ⟨rfl, rest⟩ := label_determined _ _ _ _ (by simp [Ends, wordChar, chars_text]) (by simp [Ends, wordChar, chars_text]) h
    exact ⟨rfl, List.append_cancel_left rest⟩
  case instruction.instruction a b =>
    simp only [item, chars_append, List.append_assoc] at h
    obtain ⟨rfl, rest⟩ := instruction_closed _ _ _ _ (List.append_cancel_left h)
    exact ⟨rfl, rest⟩
  case terminator.terminator a b =>
    simp only [item, chars_append, List.append_assoc] at h
    obtain ⟨rfl, rest⟩ := terminator_closed _ _ _ _ (List.append_cancel_left h)
    exact ⟨rfl, rest⟩
  case endFunction.endFunction => exact ⟨rfl, List.append_cancel_left h⟩
  case blank.blank => exact ⟨rfl, List.append_cancel_left h⟩
  case instruction.terminator a b =>
    obtain ⟨_, _, shape, start⟩ := instruction_head a
    obtain ⟨_, _, shape', notLocal, notCall⟩ := terminator_head b
    simp [item, chars_append, chars_text, shape, shape'] at h
    rcases start with rfl | rfl
    · exact (notLocal h.1.symm).elim
    · exact (notCall h.1.symm).elim
  case terminator.instruction b a =>
    obtain ⟨_, _, shape, start⟩ := instruction_head a
    obtain ⟨_, _, shape', notLocal, notCall⟩ := terminator_head b
    simp [item, chars_append, chars_text, shape, shape'] at h
    rcases start with rfl | rfl
    · exact (notLocal h.1).elim
    · exact (notCall h.1).elim
  all_goals
    exfalso
    dsimp only at h
  case constant.label g bytes l | label.constant l g bytes =>
    obtain ⟨_, shape⟩ := constant_head g bytes
    obtain ⟨_, _, shape', _, _, other, _, _⟩ := label_head l
    rw [shape] at h
    simp only [item, chars_append, List.append_assoc, shape', List.cons_append, List.cons.injEq] at h
    first | exact other h.1 | exact other h.1.symm
  case constant.declare g bytes _ _ _ | constant.define g bytes _ _ _ _ | constant.instruction g bytes _
      | constant.terminator g bytes _ | constant.endFunction g bytes | constant.blank g bytes
      | declare.constant _ _ _ g bytes | define.constant _ _ _ _ g bytes | instruction.constant _ g bytes
      | terminator.constant _ g bytes | endFunction.constant g bytes | blank.constant g bytes =>
    obtain ⟨_, shape⟩ := constant_head g bytes
    rw [shape] at h
    simp [item, chars_append, chars_text] at h
  all_goals
    first
    | (simp [item, chars_append, chars_text] at h; done)
    | (obtain ⟨_, _, shape', d, space, _, brace, line⟩ := label_head ‹Label›
       simp [item, chars_append, chars_text, shape'] at h
       first
       | exact d h.1 | exact space h.1 | exact brace h.1 | exact line h.1
       | exact d h.1.symm | exact space h.1.symm | exact brace h.1.symm | exact line h.1.symm)

/-- **The renderer is injective.** Two item lists with the same LLVM text are equal. -/
theorem render_injective {items items' : List Item} (same : render items = render items') : items = items' := by
  have lines : ∀ {as bs : List Item},
      as.flatMap (fun i => chars (item i)) = bs.flatMap (fun i => chars (item i)) → as = bs := by
    have nonempty : ∀ i, chars (item i) ≠ [] := by
      intro i empty
      cases i with
      | constant name => obtain ⟨_, shape⟩ := global_head name; simp [item, chars_append, shape] at empty
      | label l => simp [item, chars_append, chars_text] at empty
      | _ => simp [item, chars_append, chars_text] at empty
    intro as
    induction as with
    | nil =>
      intro bs h
      cases bs with
      | nil => rfl
      | cons b bs => exact (nonempty b (List.append_eq_nil_iff.mp h.symm).1).elim
    | cons a as ih =>
      intro bs h
      cases bs with
      | nil => exact (nonempty a (List.append_eq_nil_iff.mp h).1).elim
      | cons b bs =>
        obtain ⟨rfl, rest⟩ := item_closed _ _ _ _ h
        rw [ih rest]
  have text := congrArg String.toList same
  simp only [render, toList_renderPieces] at text
  refine lines ?_
  simpa [chars, List.flatMap_assoc, item_eq] using text

end Concrete.Backend.LLVMText
