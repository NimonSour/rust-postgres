//! An internal crate for `postgres-types`.

#![recursion_limit = "256"]
extern crate proc_macro;

use proc_macro::TokenStream;
use syn::parse_macro_input;

mod accepts;
mod case;
mod composites;
mod enums;
mod fromsql;
mod attribute;
mod tosql;
// new mods
mod ultra;
mod model;



#[proc_macro_derive(ToSql, attributes(postgres))]
pub fn derive_tosql(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input);

    tosql::expand_derive_tosql(input)
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
}

#[proc_macro_derive(FromSql, attributes(postgres))]
pub fn derive_fromsql(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input);

    fromsql::expand_derive_fromsql(input)
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
}


//-----------------------------
use syn::{parse2, File, Item, Meta };

#[proc_macro_attribute]
pub fn show( _attr: proc_macro::TokenStream, input: proc_macro::TokenStream ) -> proc_macro::TokenStream {

    let input_1 = input.clone();
    let item = &mut parse_macro_input!(input_1 as Item);
    

    let attrs = match item {
        Item::Struct(s) => &s.attrs,
        Item::Enum(e) => &e.attrs,
        _ => {
            return syn::Error::new( proc_macro2::Span::call_site(),"expected a 'struct' or 'enum' as input".to_string()).to_compile_error().into();
        }
    };

    match attribute::sort_attrs(attrs,"derive"){
        Ok(nested) => {
            let mut msg = String::new();
            if nested.is_empty() {
                return syn::Error::new( proc_macro2::Span::call_site(),format!(" missing #[derive(...)] attribute; \n help: Make sure '#[show]' is placed above #[derive(...)] macro!")).to_compile_error().into();
            }

            for m in nested { 

                let path = match m {
                    Meta::Path(p) => p,
                    _ => continue,
                };

                if path.is_ident("ToSql") {
                    msg += "\n// -------------------------------- ToSql \n";

                    msg += &match doc_comment( derive_tosql(input.clone())){
                        Ok(m) => m,
                        Err(e) => return e.to_compile_error().into(),
                    }; 

                } else if path.is_ident("FromSql") {
                    msg += "\n// -------------------------------- FromSql\n";

                    msg += &match doc_comment( derive_fromsql(input.clone())){
                        Ok(m) => m,
                        Err(e) => return e.to_compile_error().into(),
                    };
                }
            }
            return quote::quote!{
                #[doc = #msg]
                #item 
            }.into()
        },
        Err(e) => return syn::Error::new( proc_macro2::Span::call_site(),format!("failed to parse derive attribute: {e}")).to_compile_error().into(),
    }    

    fn derive_tosql(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input);

    tosql::expand_derive_tosql(input)
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
    }

    fn derive_fromsql(input: TokenStream) -> TokenStream {
    let input = parse_macro_input!(input);

    fromsql::expand_derive_fromsql(input)
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
    }

    fn doc_comment(ts: TokenStream ) -> Result<String,syn::Error> {

        let mut msg_code = "```rust,ignore \n".to_string();            
    
        if let Ok(edifile) =  parse2::<File>(ts.into()){
            msg_code += &prettyplease::unparse(&edifile);
            msg_code += "\n```\n";
            return Ok(msg_code);
        } else {
            let e = "Failed to parse TokenStream to syn::File.";
            return Err(syn::Error::new( proc_macro2::Span::call_site(),  e ))
        }
    }
}

/// 
/// 
/// 1) all methods should start with `sql_`
/// 2) to exclude a method from final `sql` prefix it with an underscore like `_sql_`
/// 3) the macro can take one argument only and that is Visibility of future `sql` method 
/// 
/// ```rust
/// #[postgres_types::migrate(pub)]
/// #[postgres_types::migrate(pub(crate))]
/// #[postgres_types::migrate(in super::foo)]
/// ```
/// 
/// 
/// It will need a method to dedupe all the SQL like this :
/// ```rust
///use pg_query::{parse,Context};
///use std::error::Error;
///
///pub fn dedupe_pg_sql(sql: &str) -> Result<String, Box<dyn Error>> {
///    let parsed = parse(sql)?;
///    let mut seen: Vec<String> = Vec::new();
///
///    // Only iterate top-level statements
///    for (node,_n,ctx,_b) in parsed.protobuf.nodes() {
///        if let Context::None = ctx {
///            let sql_text = node.deparse()?;
///    
///            // Deduplicate preserving order (no HashMap)
///            if !seen.iter().any(|x| x == &sql_text) {
///                seen.push(sql_text.clone());
///            }
///        }
///    }
///
///    // Join with semicolons 
///    let mut out = seen.join(";");
///    if !out.ends_with(';') { out.push(';'); }
///
///    Ok(out)
///}
///
/// ```
#[proc_macro_attribute]
pub fn migrate( attr: proc_macro::TokenStream, input: proc_macro::TokenStream ) -> proc_macro::TokenStream {
    use quote::quote;

    let res_vis= 
    match syn::parse::<syn::Visibility>(attr.clone().into()){
        Ok(v) => v,
        Err(_) => {
            let msg = "expected a Rust visibility, e.g., pub, pub(crate), pub(in ...)";
            return syn::Error::new_spanned(Into::<proc_macro2::TokenStream>::into(attr), msg).to_compile_error().into()
        },
    };


    let input_1 = input.clone();
    let item_impl = &mut syn::parse_macro_input!(input_1 as syn::ItemImpl);
    let var_ident = quote::format_ident!("var_____");
    let mut  body_stmts = quote!{ let mut #var_ident = String::new(); };

    for impl_item in item_impl.items.iter() {

        match  crate::ultra::turbofish::from_type(&item_impl.self_ty){

            Ok( self_ty_turbo ) => {
                if let syn::ImplItem::Fn(syn::ImplItemFn{ sig: syn::Signature {ident,..},..}) = impl_item {
                    if ident.to_string().starts_with("sql_"){

                        let stmt = quote!{ #var_ident += & #self_ty_turbo :: #ident  () ; };
                        body_stmts = quote!{ #body_stmts #stmt };

                    } 
                    else if ident.to_string().starts_with("_sql_"){
                        continue;
                    } else {
                        let msg = "Prefix with 'sql_' all method names! Prefixing with '_sql_' will not include the method in sql-list within 'sql' method.";
                        return syn::Error::new_spanned(ident, msg).to_compile_error().into()
                    }
                }
            },
            Err(e) => { return e.to_compile_error().into() },
        }
    }
    // return variale String 
    body_stmts = quote!{ #body_stmts #var_ident };
    
    let method = quote![
        #res_vis fn sql () -> String {
            #body_stmts
        }
        ];

        let new_item_impl: syn::ItemImpl = syn::parse_quote!( impl Self { #method } );

        for item in new_item_impl.items.iter() {
            if let syn::ImplItem::Fn(_) = item {
                item_impl.items.push(item.clone());

            }
        }


    quote!( #item_impl).into()
}
