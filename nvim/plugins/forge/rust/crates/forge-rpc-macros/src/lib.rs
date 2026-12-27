//! Derive command registrations from service handler signatures.

use {
  proc_macro::TokenStream,
  quote::quote,
  syn::{Error, FnArg, ImplItem, ItemImpl, LitStr, ReturnType, parse_macro_input},
};

/// Bind each `#[command("method")]` function to its request and success type.
/// Handlers receive `&self`, owned parameters and optionally the request context.
#[proc_macro_attribute]
pub fn commands(args: TokenStream, item: TokenStream) -> TokenStream {
  parse_macro_input!(args as syn::parse::Nothing);
  let service = parse_macro_input!(item as ItemImpl);
  expand(service).unwrap_or_else(|error| error.into_compile_error().into())
}

fn expand(mut service: ItemImpl) -> syn::Result<TokenStream> {
  let owner = &service.self_ty;
  let mut service_result = None;
  let mut handlers = Vec::new();
  for item in &mut service.items {
    let ImplItem::Fn(function) = item else { continue };
    let Some(index) = function.attrs.iter().position(|attr| attr.path().is_ident("command"))
    else { continue };
    let method = function.attrs.remove(index).parse_args::<LitStr>()?;
    let signature = &function.sig;
    let handler = &signature.ident;
    let Some(FnArg::Typed(input)) = signature.inputs.iter().nth(1) else {
      return Err(Error::new_spanned(signature, "expected &self and request parameters"));
    };
    let input = &input.ty;
    let ReturnType::Type(_, result) = &signature.output else {
      return Err(Error::new_spanned(signature, "commands must return Result<T>"));
    };
    service_result.get_or_insert_with(|| result.clone());
    let wait = signature.asyncness.map(|_| quote!(.await));
    let with_context = signature.inputs.len() == 3;
    let context = with_context.then(|| quote! {
      let context = forge_protocol::RequestContext::new(request.id, session, sender.clone());
    });
    let argument = with_context.then(|| quote!(, &context));
    handlers.push(quote! {
      let service = ::std::sync::Arc::clone(&self);
      add(#method, Box::new(move |session, mut request, sender| {
        let params: #input = request.take_params()?;
        #context
        let service = ::std::sync::Arc::clone(&service);
        Ok(Box::pin(async move {
          let result = service.#handler(params #argument)#wait?;
          Ok(forge_protocol::CommandOutput::encode(result)?)
        }))
      }));
    });
  }
  let result = service_result.ok_or_else(|| {
    Error::new_spanned(owner, "expected at least one #[command] handler")
  })?;
  Ok(quote! {
    #service

    impl<E> forge_protocol::Commands<E> for #owner
    where
      E: From<<#result as forge_protocol::CommandResult>::Error>
        + From<forge_protocol::DecodeError>
        + From<forge_protocol::DeliveryError>,
    {
      fn register(
        self: ::std::sync::Arc<Self>,
        mut add: impl FnMut(&'static str, forge_protocol::Handler<E>),
      ) {
        #(#handlers)*
      }
    }
  }.into())
}
