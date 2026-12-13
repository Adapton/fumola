//! A text literal's escapes are the characters they stand for (Motoko's escapes): each named escape equals its
//! \u{...} form, and a program writes JSON, with its quotes, as JSON.
use fumola::check::assert_vm_eval as assert_;

#[test]
fn named_escapes_are_their_characters() {
    assert_(r#""\n" == "\u{a}""#, "true");
    assert_(r#""\t" == "\u{9}""#, "true");
    assert_(r#""\"" == "\u{22}""#, "true");
    assert_(r#""\\" == "\u{5c}""#, "true");
    assert_(r#""\u{41}" == "A""#, "true");
    assert_(r#""a\nb" == "a\\nb""#, "false");
}

#[test]
fn a_char_literal_escape() {
    assert_(r#"'\n' == '\u{a}'"#, "true");
}
