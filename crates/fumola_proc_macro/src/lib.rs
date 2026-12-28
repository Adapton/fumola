//! Compile a Fumola string literal to a syntax tree.
use proc_macro::TokenStream;
use quote::quote;

/// Parse a string literal during compilation. The result is a reference to
/// one immutable program per expansion and thread. The AST contains Rc data.
#[proc_macro]
pub fn parse_static(input: TokenStream) -> TokenStream {
    let literal = syn::parse_macro_input!(input as syn::LitStr);
    let parsed = match fumola::check::parse(&literal.value()) {
        Ok(p) => p,
        Err(err) => return syn::Error::new(literal.span(), format!("Fumola parse error: {err:?}"))
            .to_compile_error().into(),
    };
    let json = match serde_json::to_string(&parsed) {
        Ok(s) => s,
        Err(err) => return syn::Error::new(literal.span(), err).to_compile_error().into(),
    };
    quote! {{
        ::std::thread_local! {
            static PROGRAM: &'static ::fumola::ast::Prog = {
                let tree = ::fumola::__decode_static(#json);
                ::std::boxed::Box::leak(::std::boxed::Box::new(tree))
            };
        }
        PROGRAM.with(|p| *p)
    }}.into()
}
