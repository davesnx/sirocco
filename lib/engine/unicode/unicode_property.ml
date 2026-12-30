(** Unicode property resolution for RegExp \p{} escapes.

    Maps property name strings to membership test functions.
    Supports General Category, Binary Properties, and Script properties
    per ES2024 22.2.2.8 (UnicodePropertyNameAndValue). *)

type property_test = Uchar.t -> bool

(* ================================================================== *)
(* General Category Resolution                                         *)
(* ================================================================== *)

(** Resolve a General Category name to a test function. Supports both long names
    ("Letter") and short names ("L"), including subcategories ("Lu",
    "Uppercase_Letter"). *)
let resolve_general_category name : property_test option =
  let test gc_list u = List.mem (Uucp.Gc.general_category u) gc_list in
  match name with
  (* Major categories *)
  | "Letter" | "L" -> Some (test [ `Lu; `Ll; `Lt; `Lm; `Lo ])
  | "Cased_Letter" | "LC" -> Some (test [ `Lu; `Ll; `Lt ])
  | "Mark" | "M" | "Combining_Mark" -> Some (test [ `Mn; `Mc; `Me ])
  | "Number" | "N" -> Some (test [ `Nd; `Nl; `No ])
  | "Punctuation" | "P" | "punct" ->
      Some (test [ `Pc; `Pd; `Ps; `Pe; `Pi; `Pf; `Po ])
  | "Symbol" | "S" -> Some (test [ `Sc; `Sk; `Sm; `So ])
  | "Separator" | "Z" -> Some (test [ `Zs; `Zl; `Zp ])
  | "Other" | "C" -> Some (test [ `Cc; `Cf; `Cs; `Co; `Cn ])
  (* Subcategories *)
  | "Uppercase_Letter" | "Lu" -> Some (test [ `Lu ])
  | "Lowercase_Letter" | "Ll" -> Some (test [ `Ll ])
  | "Titlecase_Letter" | "Lt" -> Some (test [ `Lt ])
  | "Modifier_Letter" | "Lm" -> Some (test [ `Lm ])
  | "Other_Letter" | "Lo" -> Some (test [ `Lo ])
  | "Nonspacing_Mark" | "Mn" -> Some (test [ `Mn ])
  | "Spacing_Mark" | "Mc" -> Some (test [ `Mc ])
  | "Enclosing_Mark" | "Me" -> Some (test [ `Me ])
  | "Decimal_Number" | "Nd" | "digit" -> Some (test [ `Nd ])
  | "Letter_Number" | "Nl" -> Some (test [ `Nl ])
  | "Other_Number" | "No" -> Some (test [ `No ])
  | "Connector_Punctuation" | "Pc" -> Some (test [ `Pc ])
  | "Dash_Punctuation" | "Pd" -> Some (test [ `Pd ])
  | "Open_Punctuation" | "Ps" -> Some (test [ `Ps ])
  | "Close_Punctuation" | "Pe" -> Some (test [ `Pe ])
  | "Initial_Punctuation" | "Pi" -> Some (test [ `Pi ])
  | "Final_Punctuation" | "Pf" -> Some (test [ `Pf ])
  | "Other_Punctuation" | "Po" -> Some (test [ `Po ])
  | "Math_Symbol" | "Sm" -> Some (test [ `Sm ])
  | "Currency_Symbol" | "Sc" -> Some (test [ `Sc ])
  | "Modifier_Symbol" | "Sk" -> Some (test [ `Sk ])
  | "Other_Symbol" | "So" -> Some (test [ `So ])
  | "Space_Separator" | "Zs" -> Some (test [ `Zs ])
  | "Line_Separator" | "Zl" -> Some (test [ `Zl ])
  | "Paragraph_Separator" | "Zp" -> Some (test [ `Zp ])
  | "Control" | "Cc" | "cntrl" -> Some (test [ `Cc ])
  | "Format" | "Cf" -> Some (test [ `Cf ])
  | "Surrogate" | "Cs" -> Some (test [ `Cs ])
  | "Private_Use" | "Co" -> Some (test [ `Co ])
  | "Unassigned" | "Cn" -> Some (test [ `Cn ])
  | _ -> None

(* ================================================================== *)
(* Binary Property Resolution                                          *)
(* ================================================================== *)

(** Resolve a binary Unicode property name to a test function.
    Supports the properties required by ES2024 for RegExp \p{}. *)
let resolve_binary_property name : property_test option =
  match name with
  (* Core identifier properties *)
  | "ID_Start" | "IDS" -> Some Uucp.Id.is_id_start
  | "ID_Continue" | "IDC" -> Some Uucp.Id.is_id_continue
  | "XID_Start" | "XIDS" -> Some Uucp.Id.is_xid_start
  | "XID_Continue" | "XIDC" -> Some Uucp.Id.is_xid_continue
  (* Case properties *)
  | "Uppercase" | "Upper" -> Some Uucp.Case.is_upper
  | "Lowercase" | "Lower" -> Some Uucp.Case.is_lower
  | "Cased" -> Some Uucp.Case.is_cased
  | "Case_Ignorable" | "CI" -> Some Uucp.Case.is_case_ignorable
  (* Character classification *)
  | "Alphabetic" | "Alpha" -> Some Uucp.Alpha.is_alphabetic
  | "White_Space" | "space" | "WSpace" -> Some Uucp.White.is_white_space
  (* Special ranges *)
  | "ASCII" -> Some (fun u -> Uchar.to_int u <= 0x7F)
  | "Any" -> Some (fun _u -> true)
  | "Assigned" -> Some (fun u -> Uucp.Gc.general_category u <> `Cn)
  (* Emoji properties *)
  | "Emoji" -> Some Uucp.Emoji.is_emoji
  | "Emoji_Component" -> Some Uucp.Emoji.is_emoji_component
  | "Emoji_Modifier" -> Some Uucp.Emoji.is_emoji_modifier
  | "Emoji_Modifier_Base" -> Some Uucp.Emoji.is_emoji_modifier_base
  | "Emoji_Presentation" -> Some Uucp.Emoji.is_emoji_presentation
  | "Extended_Pictographic" -> Some Uucp.Emoji.is_extended_pictographic
  (* Numeric *)
  | "ASCII_Hex_Digit" | "AHex" ->
      Some
        (fun u ->
          let c = Uchar.to_int u in
          (c >= 0x30 && c <= 0x39)
          || (c >= 0x41 && c <= 0x46)
          || (c >= 0x61 && c <= 0x66))
  | "Hex_Digit" | "Hex" ->
      Some
        (fun u ->
          let c = Uchar.to_int u in
          (c >= 0x30 && c <= 0x39)
          || (c >= 0x41 && c <= 0x46)
          || (c >= 0x61 && c <= 0x66)
          || (c >= 0xFF10 && c <= 0xFF19)
          || (c >= 0xFF21 && c <= 0xFF26)
          || (c >= 0xFF41 && c <= 0xFF46))
  (* Pattern syntax *)
  | "Pattern_Syntax" -> Some Uucp.Id.is_pattern_syntax
  | "Pattern_White_Space" -> Some Uucp.Id.is_pattern_white_space
  (* Other common binary properties *)
  | "Dash" ->
      Some
        (fun u ->
          let c = Uchar.to_int u in
          c = 0x002D || c = 0x058A || c = 0x05BE || c = 0x1400 || c = 0x1806
          || (c >= 0x2010 && c <= 0x2015)
          || c = 0x2E17 || c = 0x2E1A || c = 0x2E3A || c = 0x2E3B || c = 0x2E40
          || c = 0x301C || c = 0x3030 || c = 0x30A0
          || (c >= 0xFE31 && c <= 0xFE32)
          || c = 0xFE58 || c = 0xFE63 || c = 0xFF0D || c = 0x10EAD)
  | "Math" -> Some (fun u -> Uucp.Gc.general_category u = `Sm)
  (* Default_Ignorable_Code_Point — commonly needed *)
  | "Default_Ignorable_Code_Point" | "DI" ->
      Some
        (fun u ->
          let c = Uchar.to_int u in
          c = 0x00AD (* SOFT HYPHEN *)
          || c = 0x034F (* COMBINING GRAPHEME JOINER *)
          || c = 0x061C (* ARABIC LETTER MARK *)
          || (c >= 0x115F && c <= 0x1160) (* HANGUL FILLERS *)
          || (c >= 0x17B4 && c <= 0x17B5) (* KHMER VOWEL INHERENT *)
          || (c >= 0x180B && c <= 0x180F) (* MONGOLIAN FREE VARIATION *)
          || (c >= 0x200B && c <= 0x200F) (* ZERO WIDTH SPACE .. R-L MARK *)
          || (c >= 0x202A && c <= 0x202E) (* BIDI CONTROLS *)
          || (c >= 0x2060 && c <= 0x206F) (* WORD JOINER .. *)
          || c = 0x3164 (* HANGUL FILLER *)
          || (c >= 0xFE00 && c <= 0xFE0F) (* VARIATION SELECTORS *)
          || c = 0xFEFF (* ZERO WIDTH NO-BREAK SPACE *)
          || c = 0xFFA0 (* HALFWIDTH HANGUL FILLER *)
          || (c >= 0xFFF0 && c <= 0xFFF8) (* INTERLINEAR ANNOTATIONS *)
          || (c >= 0x1BCA0 && c <= 0x1BCA3) (* SHORTHAND CONTROLS *)
          || (c >= 0x1D173 && c <= 0x1D17A) (* MUSICAL SYMBOLS *)
          || (c >= 0xE0000 && c <= 0xE0FFF)
          (* TAGS + VS SUPPLEMENT *))
  (* Noncharacter_Code_Point *)
  | "Noncharacter_Code_Point" | "NChar" ->
      Some
        (fun u ->
          let c = Uchar.to_int u in
          (c >= 0xFDD0 && c <= 0xFDEF)
          || (c land 0xFFFE = 0xFFFE && c <= 0x10FFFF))
  | _ -> None

(* ================================================================== *)
(* Script Resolution                                                   *)
(* ================================================================== *)

(** Map a script name string to a Uucp.Script.t value. *)
let script_of_name name : Uucp.Script.t option =
  match name with
  | "Adlam" | "Adlm" -> Some `Adlm
  | "Ahom" -> Some `Ahom
  | "Anatolian_Hieroglyphs" | "Hluw" -> Some `Hluw
  | "Arabic" | "Arab" -> Some `Arab
  | "Armenian" | "Armn" -> Some `Armn
  | "Avestan" | "Avst" -> Some `Avst
  | "Balinese" | "Bali" -> Some `Bali
  | "Bamum" | "Bamu" -> Some `Bamu
  | "Bassa_Vah" | "Bass" -> Some `Bass
  | "Batak" | "Batk" -> Some `Batk
  | "Bengali" | "Beng" -> Some `Beng
  | "Bhaiksuki" | "Bhks" -> Some `Bhks
  | "Bopomofo" | "Bopo" -> Some `Bopo
  | "Brahmi" | "Brah" -> Some `Brah
  | "Braille" | "Brai" -> Some `Brai
  | "Buginese" | "Bugi" -> Some `Bugi
  | "Buhid" | "Buhd" -> Some `Buhd
  | "Canadian_Aboriginal" | "Cans" -> Some `Cans
  | "Carian" | "Cari" -> Some `Cari
  | "Caucasian_Albanian" | "Aghb" -> Some `Aghb
  | "Chakma" | "Cakm" -> Some `Cakm
  | "Cham" -> Some `Cham
  | "Cherokee" | "Cher" -> Some `Cher
  | "Chorasmian" | "Chrs" -> Some `Chrs
  | "Common" | "Zyyy" -> Some `Zyyy
  | "Coptic" | "Copt" | "Qaac" -> Some `Copt
  | "Cuneiform" | "Xsux" -> Some `Xsux
  | "Cypriot" | "Cprt" -> Some `Cprt
  | "Cypro_Minoan" | "Cpmn" -> Some `Cpmn
  | "Cyrillic" | "Cyrl" -> Some `Cyrl
  | "Deseret" | "Dsrt" -> Some `Dsrt
  | "Devanagari" | "Deva" -> Some `Deva
  | "Dives_Akuru" | "Diak" -> Some `Diak
  | "Dogra" | "Dogr" -> Some `Dogr
  | "Duployan" | "Dupl" -> Some `Dupl
  | "Egyptian_Hieroglyphs" | "Egyp" -> Some `Egyp
  | "Elbasan" | "Elba" -> Some `Elba
  | "Elymaic" | "Elym" -> Some `Elym
  | "Ethiopic" | "Ethi" -> Some `Ethi
  | "Georgian" | "Geor" -> Some `Geor
  | "Glagolitic" | "Glag" -> Some `Glag
  | "Gothic" | "Goth" -> Some `Goth
  | "Grantha" | "Gran" -> Some `Gran
  | "Greek" | "Grek" -> Some `Grek
  | "Gujarati" | "Gujr" -> Some `Gujr
  | "Gunjala_Gondi" | "Gong" -> Some `Gong
  | "Gurmukhi" | "Guru" -> Some `Guru
  | "Han" | "Hani" -> Some `Hani
  | "Hangul" | "Hang" -> Some `Hang
  | "Hanifi_Rohingya" | "Rohg" -> Some `Rohg
  | "Hanunoo" | "Hano" -> Some `Hano
  | "Hatran" | "Hatr" -> Some `Hatr
  | "Hebrew" | "Hebr" -> Some `Hebr
  | "Hiragana" | "Hira" -> Some `Hira
  | "Imperial_Aramaic" | "Armi" -> Some `Armi
  | "Inherited" | "Zinh" | "Qaai" -> Some `Zinh
  | "Inscriptional_Pahlavi" | "Phli" -> Some `Phli
  | "Inscriptional_Parthian" | "Prti" -> Some `Prti
  | "Javanese" | "Java" -> Some `Java
  | "Kaithi" | "Kthi" -> Some `Kthi
  | "Kannada" | "Knda" -> Some `Knda
  | "Katakana" | "Kana" -> Some `Kana
  | "Kayah_Li" | "Kali" -> Some `Kali
  | "Kharoshthi" | "Khar" -> Some `Khar
  | "Khitan_Small_Script" | "Kits" -> Some `Kits
  | "Khmer" | "Khmr" -> Some `Khmr
  | "Khojki" | "Khoj" -> Some `Khoj
  | "Lao" | "Laoo" -> Some `Laoo
  | "Latin" | "Latn" -> Some `Latn
  | "Lepcha" | "Lepc" -> Some `Lepc
  | "Limbu" | "Limb" -> Some `Limb
  | "Linear_A" | "Lina" -> Some `Lina
  | "Linear_B" | "Linb" -> Some `Linb
  | "Lisu" -> Some `Lisu
  | "Lycian" | "Lyci" -> Some `Lyci
  | "Lydian" | "Lydi" -> Some `Lydi
  | "Mahajani" | "Mahj" -> Some `Mahj
  | "Makasar" | "Maka" -> Some `Maka
  | "Malayalam" | "Mlym" -> Some `Mlym
  | "Mandaic" | "Mand" -> Some `Mand
  | "Manichaean" | "Mani" -> Some `Mani
  | "Marchen" | "Marc" -> Some `Marc
  | "Masaram_Gondi" | "Gonm" -> Some `Gonm
  | "Medefaidrin" | "Medf" -> Some `Medf
  | "Meetei_Mayek" | "Mtei" -> Some `Mtei
  | "Mende_Kikakui" | "Mend" -> Some `Mend
  | "Meroitic_Cursive" | "Merc" -> Some `Merc
  | "Meroitic_Hieroglyphs" | "Mero" -> Some `Mero
  | "Miao" | "Plrd" -> Some `Plrd
  | "Modi" -> Some `Modi
  | "Mongolian" | "Mong" -> Some `Mong
  | "Mro" | "Mroo" -> Some `Mroo
  | "Multani" | "Mult" -> Some `Mult
  | "Myanmar" | "Mymr" -> Some `Mymr
  | "Nabataean" | "Nbat" -> Some `Nbat
  | "Nandinagari" | "Nand" -> Some `Nand
  | "New_Tai_Lue" | "Talu" -> Some `Talu
  | "Newa" -> Some `Newa
  | "Nko" | "Nkoo" -> Some `Nkoo
  | "Nushu" | "Nshu" -> Some `Nshu
  | "Nyiakeng_Puachue_Hmong" | "Hmnp" -> Some `Hmnp
  | "Ogham" | "Ogam" -> Some `Ogam
  | "Ol_Chiki" | "Olck" -> Some `Olck
  | "Old_Hungarian" | "Hung" -> Some `Hung
  | "Old_Italic" | "Ital" -> Some `Ital
  | "Old_North_Arabian" | "Narb" -> Some `Narb
  | "Old_Permic" | "Perm" -> Some `Perm
  | "Old_Persian" | "Xpeo" -> Some `Xpeo
  | "Old_Sogdian" | "Sogd" -> Some `Sogd
  | "Old_South_Arabian" | "Sarb" -> Some `Sarb
  | "Old_Turkic" | "Orkh" -> Some `Orkh
  | "Old_Uyghur" | "Ougr" -> Some `Ougr
  | "Oriya" | "Orya" -> Some `Orya
  | "Osage" | "Osge" -> Some `Osge
  | "Osmanya" | "Osma" -> Some `Osma
  | "Pahawh_Hmong" | "Hmng" -> Some `Hmng
  | "Palmyrene" | "Palm" -> Some `Palm
  | "Pau_Cin_Hau" | "Pauc" -> Some `Pauc
  | "Phags_Pa" | "Phag" -> Some `Phag
  | "Phoenician" | "Phnx" -> Some `Phnx
  | "Psalter_Pahlavi" | "Phlp" -> Some `Phlp
  | "Rejang" | "Rjng" -> Some `Rjng
  | "Runic" | "Runr" -> Some `Runr
  | "Samaritan" | "Samr" -> Some `Samr
  | "Saurashtra" | "Saur" -> Some `Saur
  | "Sharada" | "Shrd" -> Some `Shrd
  | "Shavian" | "Shaw" -> Some `Shaw
  | "Siddham" | "Sidd" -> Some `Sidd
  | "SignWriting" | "Sgnw" -> Some `Sgnw
  | "Sinhala" | "Sinh" -> Some `Sinh
  | "Sogdian" -> Some `Sogd
  | "Sora_Sompeng" | "Sora" -> Some `Sora
  | "Soyombo" | "Soyo" -> Some `Soyo
  | "Sundanese" | "Sund" -> Some `Sund
  | "Syloti_Nagri" | "Sylo" -> Some `Sylo
  | "Syriac" | "Syrc" -> Some `Syrc
  | "Tagalog" | "Tglg" -> Some `Tglg
  | "Tagbanwa" | "Tagb" -> Some `Tagb
  | "Tai_Le" | "Tale" -> Some `Tale
  | "Tai_Tham" | "Lana" -> Some `Lana
  | "Tai_Viet" | "Tavt" -> Some `Tavt
  | "Takri" | "Takr" -> Some `Takr
  | "Tamil" | "Taml" -> Some `Taml
  | "Tangsa" | "Tnsa" -> Some `Tnsa
  | "Tangut" | "Tang" -> Some `Tang
  | "Telugu" | "Telu" -> Some `Telu
  | "Thaana" | "Thaa" -> Some `Thaa
  | "Thai" -> Some `Thai
  | "Tibetan" | "Tibt" -> Some `Tibt
  | "Tifinagh" | "Tfng" -> Some `Tfng
  | "Tirhuta" | "Tirh" -> Some `Tirh
  | "Toto" -> Some `Toto
  | "Ugaritic" | "Ugar" -> Some `Ugar
  | "Unknown" | "Zzzz" -> Some `Zzzz
  | "Vai" | "Vaii" -> Some `Vaii
  | "Vithkuqi" | "Vith" -> Some `Vith
  | "Wancho" | "Wcho" -> Some `Wcho
  | "Warang_Citi" | "Wara" -> Some `Wara
  | "Yezidi" | "Yezi" -> Some `Yezi
  | "Yi" | "Yiii" -> Some `Yiii
  | "Zanabazar_Square" | "Zanb" -> Some `Zanb
  | _ -> None

(** Resolve a Script property name to a test function. *)
let resolve_script name : property_test option =
  match script_of_name name with
  | Some sc -> Some (fun u -> Uucp.Script.script u = sc)
  | None -> None

(** Resolve a Script_Extensions property name to a test function. *)
let resolve_script_extensions name : property_test option =
  match script_of_name name with
  | Some sc -> Some (fun u -> List.mem sc (Uucp.Script.script_extensions u))
  | None -> None

(* ================================================================== *)
(* Combined Property Resolution                                        *)
(* ================================================================== *)

(** Resolve a lone property value (e.g. \p[{Letter}], \p[{ASCII}], \p[{Greek}]).
    Tries binary properties first, then general categories, then scripts. *)
let resolve_lone_value name : property_test option =
  match resolve_binary_property name with
  | Some _ as r -> r
  | None -> (
      match resolve_general_category name with
      | Some _ as r -> r
      | None -> resolve_script name)

(** Resolve a property=value pair (e.g. \p[{General_Category=Letter}],
    \p[{Script=Greek}], \p[{Script_Extensions=Latin}]). *)
let resolve_property_value ~name ~value : property_test option =
  match name with
  | "General_Category" | "gc" -> resolve_general_category value
  | "Script" | "sc" -> resolve_script value
  | "Script_Extensions" | "scx" -> resolve_script_extensions value
  | _ -> None
