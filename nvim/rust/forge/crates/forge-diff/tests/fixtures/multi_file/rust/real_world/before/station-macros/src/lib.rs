//! Compile station directory metadata into the operations client.
use proc_macro::TokenStream;
use quote::quote;
use syn::{DeriveInput, ItemFn, LitStr, parse_macro_input, parse_quote};

/// Expose the external feed name without constructing a message.
#[proc_macro_derive(FeedName, attributes(feed))]
pub fn derive_feed_name(input: TokenStream) -> TokenStream {
    let declaration = parse_macro_input!(input as DeriveInput);
    match expand_feed_name(&declaration) {
        Ok(tokens) => tokens.into(),
        Err(error) => error.to_compile_error().into(),
    }
}

/// Reject station identifiers with lowercase letters or non-ASCII digits.
#[proc_macro]
pub fn station(input: TokenStream) -> TokenStream {
    let literal = parse_macro_input!(input as LitStr);
    let value = literal.value();
    if value.len() != 3 || !value.bytes().all(|byte| byte.is_ascii_uppercase()) {
        return syn::Error::new_spanned(literal, "expected three uppercase station letters")
            .to_compile_error()
            .into();
    }
    quote!(#literal).into()
}

/// Prepend a trace line while preserving visibility, generics and attributes.
#[proc_macro_attribute]
pub fn operation(arguments: TokenStream, item: TokenStream) -> TokenStream {
    let label = parse_macro_input!(arguments as LitStr);
    let mut function = parse_macro_input!(item as ItemFn);
    let name = &function.sig.ident;
    let log = parse_quote! {
        eprintln!("[{}] {}", #label, stringify!(#name));
    };
    function.block.stmts.insert(0, log);
    quote!(#function).into()
}

fn expand_feed_name(declaration: &DeriveInput) -> syn::Result<proc_macro2::TokenStream> {
    let name = &declaration.ident;
    let mut label = LitStr::new(&name.to_string(), name.span());
    for attribute in &declaration.attrs {
        if !attribute.path().is_ident("feed") {
            continue;
        }
        attribute.parse_nested_meta(|meta| {
            if meta.path.is_ident("name") {
                label = meta.value()?.parse()?;
                Ok(())
            } else {
                Err(meta.error("expected name"))
            }
        })?;
    }

    let (implementation, parameters, bounds) = declaration.generics.split_for_impl();
    Ok(quote! {
        impl #implementation #name #parameters #bounds {
            pub const FEED_NAME: &'static str = #label;
        }
    })
}
