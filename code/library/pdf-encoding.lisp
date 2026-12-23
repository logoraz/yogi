(defpackage :yogi/library/pdf-encoding
  (:use :cl)
  (:import-from :yogi/library/cff
                #:*standard-encoding*)
  (:export #:encoding-named
           #:*win-ansi-encoding*
           #:*mac-roman-encoding*
           #:*symbol-encoding*
           #:*zapf-dingbats-encoding*
           #:*symbol-widths*
           #:*zapf-dingbats-widths*)
  (:documentation "The encodings that PDF has by name, each a vector of 256
names of glyphs with NIL where a code has none: the standard one, WinAnsi
and MacRoman, and the built in encodings of Symbol and ZapfDingbats with
the widths of their glyphs, from the AFM files of Adobe for those two
fonts, which have no outlines here. The AFM data are Copyright 1985, 1987,
1989, 1990 Adobe Systems Incorporated. Nothing here needs yogi or a
window."))

(in-package :yogi/library/pdf-encoding)

;;; Code:

(defparameter *win-ansi-encoding*
  #(nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil "space" "exclam"
    "quotedbl" "numbersign" "dollar" "percent" "ampersand" "quotesingle"
    "parenleft" "parenright" "asterisk" "plus" "comma" "hyphen" "period"
    "slash" "zero" "one" "two" "three" "four" "five" "six" "seven" "eight"
    "nine" "colon" "semicolon" "less" "equal" "greater" "question" "at" "A"
    "B" "C" "D" "E" "F" "G" "H" "I" "J" "K" "L" "M" "N" "O" "P" "Q" "R" "S"
    "T" "U" "V" "W" "X" "Y" "Z" "bracketleft" "backslash" "bracketright"
    "asciicircum" "underscore" "grave" "a" "b" "c" "d" "e" "f" "g" "h" "i"
    "j" "k" "l" "m" "n" "o" "p" "q" "r" "s" "t" "u" "v" "w" "x" "y" "z"
    "braceleft" "bar" "braceright" "asciitilde" "bullet" "Euro" "bullet"
    "quotesinglbase" "florin" "quotedblbase" "ellipsis" "dagger" "daggerdbl"
    "circumflex" "perthousand" "Scaron" "guilsinglleft" "OE" "bullet"
    "Zcaron" "bullet" "bullet" "quoteleft" "quoteright" "quotedblleft"
    "quotedblright" "bullet" "endash" "emdash" "tilde" "trademark" "scaron"
    "guilsinglright" "oe" "bullet" "zcaron" "Ydieresis" "space" "exclamdown"
    "cent" "sterling" "currency" "yen" "brokenbar" "section" "dieresis"
    "copyright" "ordfeminine" "guillemotleft" "logicalnot" "hyphen"
    "registered" "macron" "degree" "plusminus" "twosuperior" "threesuperior"
    "acute" "mu" "paragraph" "periodcentered" "cedilla" "onesuperior"
    "ordmasculine" "guillemotright" "onequarter" "onehalf" "threequarters"
    "questiondown" "Agrave" "Aacute" "Acircumflex" "Atilde" "Adieresis"
    "Aring" "AE" "Ccedilla" "Egrave" "Eacute" "Ecircumflex" "Edieresis"
    "Igrave" "Iacute" "Icircumflex" "Idieresis" "Eth" "Ntilde" "Ograve"
    "Oacute" "Ocircumflex" "Otilde" "Odieresis" "multiply" "Oslash" "Ugrave"
    "Uacute" "Ucircumflex" "Udieresis" "Yacute" "Thorn" "germandbls" "agrave"
    "aacute" "acircumflex" "atilde" "adieresis" "aring" "ae" "ccedilla"
    "egrave" "eacute" "ecircumflex" "edieresis" "igrave" "iacute"
    "icircumflex" "idieresis" "eth" "ntilde" "ograve" "oacute" "ocircumflex"
    "otilde" "odieresis" "divide" "oslash" "ugrave" "uacute" "ucircumflex"
    "udieresis" "yacute" "thorn" "ydieresis")
  "WinAnsiEncoding: Windows code page 1252, with the bullet where it has
no character.")

(defparameter *mac-roman-encoding*
  #(nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil "space" "exclam"
    "quotedbl" "numbersign" "dollar" "percent" "ampersand" "quotesingle"
    "parenleft" "parenright" "asterisk" "plus" "comma" "hyphen" "period"
    "slash" "zero" "one" "two" "three" "four" "five" "six" "seven" "eight"
    "nine" "colon" "semicolon" "less" "equal" "greater" "question" "at" "A"
    "B" "C" "D" "E" "F" "G" "H" "I" "J" "K" "L" "M" "N" "O" "P" "Q" "R" "S"
    "T" "U" "V" "W" "X" "Y" "Z" "bracketleft" "backslash" "bracketright"
    "asciicircum" "underscore" "grave" "a" "b" "c" "d" "e" "f" "g" "h" "i"
    "j" "k" "l" "m" "n" "o" "p" "q" "r" "s" "t" "u" "v" "w" "x" "y" "z"
    "braceleft" "bar" "braceright" "asciitilde" nil "Adieresis" "Aring"
    "Ccedilla" "Eacute" "Ntilde" "Odieresis" "Udieresis" "aacute" "agrave"
    "acircumflex" "adieresis" "atilde" "aring" "ccedilla" "eacute" "egrave"
    "ecircumflex" "edieresis" "iacute" "igrave" "icircumflex" "idieresis"
    "ntilde" "oacute" "ograve" "ocircumflex" "odieresis" "otilde" "uacute"
    "ugrave" "ucircumflex" "udieresis" "dagger" "degree" "cent" "sterling"
    "section" "bullet" "paragraph" "germandbls" "registered" "copyright"
    "trademark" "acute" "dieresis" "notequal" "AE" "Oslash" "infinity"
    "plusminus" "lessequal" "greaterequal" "yen" "mu" "partialdiff"
    "summation" "product" "pi" "integral" "ordfeminine" "ordmasculine"
    "Omega" "ae" "oslash" "questiondown" "exclamdown" "logicalnot" "radical"
    "florin" "approxequal" "Delta" "guillemotleft" "guillemotright"
    "ellipsis" "space" "Agrave" "Atilde" "Otilde" "OE" "oe" "endash" "emdash"
    "quotedblleft" "quotedblright" "quoteleft" "quoteright" "divide"
    "lozenge" "ydieresis" "Ydieresis" "fraction" "currency" "guilsinglleft"
    "guilsinglright" "fi" "fl" "daggerdbl" "periodcentered" "quotesinglbase"
    "quotedblbase" "perthousand" "Acircumflex" "Ecircumflex" "Aacute"
    "Edieresis" "Egrave" "Iacute" "Icircumflex" "Idieresis" "Igrave" "Oacute"
    "Ocircumflex" nil "Ograve" "Uacute" "Ucircumflex" "Ugrave" "dotlessi"
    "circumflex" "tilde" "macron" "breve" "dotaccent" "ring" "cedilla"
    "hungarumlaut" "ogonek" "caron")
  "MacRomanEncoding.")

(defparameter *symbol-encoding*
  #(nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil "space" "exclam"
    "universal" "numbersign" "existential" "percent" "ampersand" "suchthat"
    "parenleft" "parenright" "asteriskmath" "plus" "comma" "minus" "period"
    "slash" "zero" "one" "two" "three" "four" "five" "six" "seven" "eight"
    "nine" "colon" "semicolon" "less" "equal" "greater" "question"
    "congruent" "Alpha" "Beta" "Chi" "Delta" "Epsilon" "Phi" "Gamma" "Eta"
    "Iota" "theta1" "Kappa" "Lambda" "Mu" "Nu" "Omicron" "Pi" "Theta" "Rho"
    "Sigma" "Tau" "Upsilon" "sigma1" "Omega" "Xi" "Psi" "Zeta" "bracketleft"
    "therefore" "bracketright" "perpendicular" "underscore" "radicalex"
    "alpha" "beta" "chi" "delta" "epsilon" "phi" "gamma" "eta" "iota" "phi1"
    "kappa" "lambda" "mu" "nu" "omicron" "pi" "theta" "rho" "sigma" "tau"
    "upsilon" "omega1" "omega" "xi" "psi" "zeta" "braceleft" "bar"
    "braceright" "similar" nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil "Upsilon1" "minute" "lessequal" "fraction" "infinity"
    "florin" "club" "diamond" "heart" "spade" "arrowboth" "arrowleft"
    "arrowup" "arrowright" "arrowdown" "degree" "plusminus" "second"
    "greaterequal" "multiply" "proportional" "partialdiff" "bullet" "divide"
    "notequal" "equivalence" "approxequal" "ellipsis" "arrowvertex"
    "arrowhorizex" "carriagereturn" "aleph" "Ifraktur" "Rfraktur"
    "weierstrass" "circlemultiply" "circleplus" "emptyset" "intersection"
    "union" "propersuperset" "reflexsuperset" "notsubset" "propersubset"
    "reflexsubset" "element" "notelement" "angle" "gradient" "registerserif"
    "copyrightserif" "trademarkserif" "product" "radical" "dotmath"
    "logicalnot" "logicaland" "logicalor" "arrowdblboth" "arrowdblleft"
    "arrowdblup" "arrowdblright" "arrowdbldown" "lozenge" "angleleft"
    "registersans" "copyrightsans" "trademarksans" "summation" "parenlefttp"
    "parenleftex" "parenleftbt" "bracketlefttp" "bracketleftex"
    "bracketleftbt" "bracelefttp" "braceleftmid" "braceleftbt" "braceex" nil
    "angleright" "integral" "integraltp" "integralex" "integralbt"
    "parenrighttp" "parenrightex" "parenrightbt" "bracketrighttp"
    "bracketrightex" "bracketrightbt" "bracerighttp" "bracerightmid"
    "bracerightbt" nil)
  "The built in encoding of the font Symbol.")

(defparameter *zapf-dingbats-encoding*
  #(nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil "space" "a1" "a2"
    "a202" "a3" "a4" "a5" "a119" "a118" "a117" "a11" "a12" "a13" "a14" "a15"
    "a16" "a105" "a17" "a18" "a19" "a20" "a21" "a22" "a23" "a24" "a25" "a26"
    "a27" "a28" "a6" "a7" "a8" "a9" "a10" "a29" "a30" "a31" "a32" "a33" "a34"
    "a35" "a36" "a37" "a38" "a39" "a40" "a41" "a42" "a43" "a44" "a45" "a46"
    "a47" "a48" "a49" "a50" "a51" "a52" "a53" "a54" "a55" "a56" "a57" "a58"
    "a59" "a60" "a61" "a62" "a63" "a64" "a65" "a66" "a67" "a68" "a69" "a70"
    "a71" "a72" "a73" "a74" "a203" "a75" "a204" "a76" "a77" "a78" "a79" "a81"
    "a82" "a83" "a84" "a97" "a98" "a99" "a100" nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil "a101" "a102" "a103" "a104" "a106"
    "a107" "a108" "a112" "a111" "a110" "a109" "a120" "a121" "a122" "a123"
    "a124" "a125" "a126" "a127" "a128" "a129" "a130" "a131" "a132" "a133"
    "a134" "a135" "a136" "a137" "a138" "a139" "a140" "a141" "a142" "a143"
    "a144" "a145" "a146" "a147" "a148" "a149" "a150" "a151" "a152" "a153"
    "a154" "a155" "a156" "a157" "a158" "a159" "a160" "a161" "a163" "a164"
    "a196" "a165" "a192" "a166" "a167" "a168" "a169" "a170" "a171" "a172"
    "a173" "a162" "a174" "a175" "a176" "a177" "a178" "a179" "a193" "a180"
    "a199" "a181" "a200" "a182" nil "a201" "a183" "a184" "a197" "a185" "a194"
    "a198" "a186" "a195" "a187" "a188" "a189" "a190" "a191" nil)
  "The built in encoding of the font ZapfDingbats.")

(defparameter *symbol-widths*
  #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 250 333
    713 500 549 833 778 439 333 333 500 549 250 549 250 278 500 500 500 500
    500 500 500 500 500 500 278 278 549 549 549 444 549 722 667 722 612 611
    763 603 722 333 631 722 686 889 722 722 768 741 556 592 611 690 439 768
    645 795 611 333 863 333 658 500 500 631 549 549 494 439 521 411 603 329
    603 549 549 576 521 549 549 521 549 603 439 576 713 686 493 686 494 480
    200 480 549 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
    0 0 0 620 247 549 167 713 500 753 753 753 753 1042 987 603 987 603 400
    549 411 549 549 713 494 460 549 549 549 549 1000 603 1000 658 823 686 795
    987 768 768 823 768 768 713 713 713 713 713 713 713 768 713 790 790 890
    823 549 250 713 603 603 1042 987 603 987 603 494 329 790 790 786 713 384
    384 384 384 384 384 494 494 494 494 0 329 274 686 686 686 384 384 384 384
    384 384 494 494 494 0)
  "The widths of the glyphs of Symbol by code, in thousandths of an em.")

(defparameter *zapf-dingbats-widths*
  #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 278 974
    961 974 980 719 789 790 791 690 960 939 549 855 911 933 911 945 974 755
    846 762 761 571 677 763 760 759 754 494 552 537 577 692 786 788 788 790
    793 794 816 823 789 841 823 833 816 831 923 744 723 749 790 792 695 776
    768 792 759 707 708 682 701 826 815 789 789 707 687 696 689 786 787 713
    791 785 791 873 761 762 762 759 759 892 892 788 784 438 138 277 415 392
    392 668 668 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
    0 0 0 732 544 544 910 667 760 760 776 595 694 626 788 788 788 788 788 788
    788 788 788 788 788 788 788 788 788 788 788 788 788 788 788 788 788 788
    788 788 788 788 788 788 788 788 788 788 788 788 788 788 788 788 894 838
    1016 458 748 924 748 918 927 928 928 834 873 828 924 924 917 930 931 463
    883 836 836 867 867 696 696 874 0 874 760 946 771 865 771 888 967 888 831
    873 927 970 918 0)
  "The widths of the glyphs of ZapfDingbats by code, in thousandths of an
em.")

(defun encoding-named (name)
  "Return the vector of names of the encoding NAME, a keyword as a PDF name
is, or NIL when it is not one that is known."
  (case name
    (:|StandardEncoding| *standard-encoding*)
    (:|WinAnsiEncoding| *win-ansi-encoding*)
    (:|MacRomanEncoding| *mac-roman-encoding*)
    (t nil)))
