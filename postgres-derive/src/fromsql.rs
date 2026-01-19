use proc_macro2::{TokenStream};
use quote::{format_ident, quote};
use std::iter;
use syn::{ Data, DataStruct, DeriveInput,Error, Fields, Ident, Type, Lifetime };

use crate::accepts;
use crate::composites::Field;
use crate::enums::Variant;
use crate::attribute::ImplTrSql;
use crate::model::{self,NameExpr, PgToooT};


pub fn expand_derive_fromsql(input: DeriveInput) -> Result<TokenStream, Error> {
    
    let mut out = vec![];
    for ImplTrSql::<PgToooT> {
        self_,
        trait_,
        name,
        overrides, 
        wrap } in &ImplTrSql::<PgToooT>::into_iter(&input)? {
        
        let wrap = wrap.as_ref();
        let lifetime = &trait_.get_lifetime();

        let (accepts_body, to_sql_body) = if overrides.transparent {
            match input.data {
                Data::Struct(DataStruct {
                    fields: Fields::Unnamed(ref fields),
                    ..
                }) if fields.unnamed.len() == 1 => {
                    let field = fields.unnamed.first().unwrap();
                    (
                        accepts::transparent_body(field),
                        transparent_body(&input.ident, field,wrap),
                    )
                }
                _ => {
                    return Err(Error::new_spanned(
                        input,
                        "#[postgres(transparent)] may only be applied to single field tuple structs",
                    ))
                }
            }
        } else if overrides.allow_mismatch {
            match input.data {
                Data::Enum(ref data) => {
                    let variants = data
                        .variants
                        .iter()
                        .map(|variant| Variant::parse(self_,variant, overrides.rename_all))
                        .collect::<Result<Vec<_>, _>>()?;
                    (
                        accepts::enum_body(&name, &variants, overrides.allow_mismatch),
                        enum_body(&input.ident, &variants,wrap),
                    )
                }
                _ => {
                    return Err(Error::new_spanned(
                        input,
                        "#[postgres(allow_mismatch)] may only be applied to enums",
                    ));
                }
            }
        } else {
            match input.data {
            Data::Enum(ref data) => {
                let variants = data
                    .variants
                    .iter()
                    .map(|variant| Variant::parse(self_,variant, overrides.rename_all))
                    .collect::<Result<Vec<_>, _>>()?;
                (
                    accepts::enum_body(&name, &variants, overrides.allow_mismatch),
                    enum_body(&input.ident, &variants,wrap),
                )
            }
            Data::Struct(DataStruct {
                fields: Fields::Unnamed(ref fields),
                ..
            }) if fields.unnamed.len() == 1 => {
                let field = fields.unnamed.first().unwrap();
                (
                    domain_accepts_body(&name, field),
                    domain_body(&input.ident, field,wrap),
                )
            }
            Data::Struct(DataStruct {
                fields: Fields::Named(ref fields),
                ..
            }) => {
                let fields = fields
                    .named
                    .iter()
                    .map(|field| Field::parse(self_,field, overrides.rename_all))
                    .collect::<Result<Vec<_>, _>>()?;
                (
                    accepts::composite_body(&name, trait_, &fields),
                    composite_body(&input.ident, &fields,wrap),
                )
            }
            _ => {
                return Err(Error::new_spanned(
                    input,
                    "#[derive(FromSql)] may only be applied to structs, single field tuple structs, and enums",
                ))
            }
        }
        };

        out.push({
            let (impl_sig,slf_ty) = if wrap.is_none(){
                let mut generics = input.generics.to_owned();
                model::add_bounds(&mut generics,self_,*trait_);
                let (impl_generics, _, where_clause) = generics.split_for_impl();
                // (quote! { #impl_generics #trait_<'a> for #self_ #where_clause },self_)
                (quote! { #impl_generics #trait_<#lifetime> for #self_ #where_clause },self_)
            } else {
                let PgToooT{ generics,slf,.. } = wrap.as_ref().unwrap();
                let (impl_generics, _, where_clause) = generics.split_for_impl();
                // (quote! { #impl_generics #trait_<'a> for #slf #where_clause },slf)
                (quote! { #impl_generics #trait_<#lifetime> for #slf #where_clause },slf)
            };
            impl_body( impl_sig,to_sql_body,accepts_body,slf_ty, lifetime)

        });
    }

    Ok(quote!{#(#out)*})
}

fn impl_body(impl_sig: TokenStream, to_sql_body: TokenStream, accepts_body: TokenStream, slf_ty: &Type, lifetime: &Lifetime ) -> TokenStream {
    quote! {
        impl #impl_sig {
            // fn from_sql(_type: &postgres_types::Type, buf: &'a [u8])
            fn from_sql(_type: &postgres_types::Type, buf: & #lifetime [u8])
                        -> std::result::Result< #slf_ty ,
                                            std::boxed::Box<dyn std::error::Error +
                                                            std::marker::Sync +
                                                            std::marker::Send>> {
                #to_sql_body
            }

            fn accepts(type_: &postgres_types::Type) -> bool {
                #accepts_body
            }
        }
    }
}

fn transparent_body(ident: &Ident, field: &syn::Field, wrap: Option<&PgToooT>) -> TokenStream {
    let ty = &field.ty;
    let(mut stmt_start,mut stmt_end) = (quote!{},quote!{});
    let mut stmt_self_res_ret = &quote!{};
    if let Some(PgToooT{ self_res_ret,pg_self_ident,..}) = wrap {
        stmt_start = quote!(let #pg_self_ident = );
        stmt_end = quote!(?;);
        stmt_self_res_ret = self_res_ret;
    }
    quote! {
        #stmt_start <#ty as postgres_types::FromSql>::from_sql(_type, buf).map(#ident) #stmt_end
        #stmt_self_res_ret
    }
}

fn enum_body(ident: &Ident, variants: &[Variant], wrap: Option<&PgToooT>) -> TokenStream {
    let variant_names = variants.iter().map(|v| &v.name);
    let idents = iter::repeat(ident);
    let variant_idents = variants.iter().map(|v| &v.ident);

    let(mut stmt_start,mut stmt_end) = (quote!{},quote!{});
    let mut stmt_self_res_ret = &quote!{};
    if let Some(PgToooT{ self_res_ret,pg_self_ident,..}) = wrap {
        stmt_start = quote!(let #pg_self_ident = );
        stmt_end = quote!(?;);
        stmt_self_res_ret = self_res_ret;
    }
    quote! {

        #stmt_start
        match std::str::from_utf8(buf)? {
            #(
                #variant_names => std::result::Result::Ok(#idents::#variant_idents),
            )*
            s => {
                std::result::Result::Err(
                    std::convert::Into::into(format!("invalid variant `{}`", s)))
            }
        }
        #stmt_end
        #stmt_self_res_ret
    }
}


// Domains are sometimes but not always just represented by the bare type (!?)
fn domain_accepts_body(name: &NameExpr, field: &syn::Field) -> TokenStream {
    let ty = &field.ty;
    let normal_body = accepts::domain_body(name, field);

    quote! {
        if <#ty as postgres_types::FromSql>::accepts(type_) {
            return true;
        }

        #normal_body
    }
}

fn domain_body(ident: &Ident, field: &syn::Field, wrap: Option<&PgToooT>) -> TokenStream {
    let ty = &field.ty;
    let(mut stmt_start,mut stmt_end) = (quote!{},quote!{});
    let mut stmt_self_res_ret = &quote!{};
    if let Some(PgToooT{ self_res_ret,pg_self_ident,..}) = wrap {
        stmt_start = quote!(let #pg_self_ident = );
        stmt_end = quote!(?;);
        stmt_self_res_ret = self_res_ret;
    }
    quote! {
        #stmt_start
        <#ty as postgres_types::FromSql>::from_sql(match *_type.kind() {
            postgres_types::Kind::Domain(ref _type) => _type,
            _ => _type
        }, buf).map(#ident)
        #stmt_end
        #stmt_self_res_ret
    }
}

fn composite_body(ident: &Ident, fields: &[Field], wrap: Option<&PgToooT>) -> TokenStream {
    let temp_vars = &fields
        .iter()
        .map(|f| format_ident!("__{}", f.ident))
        .collect::<Vec<_>>();
    let field_names = &fields.iter().map(|f| &f.name).collect::<Vec<_>>();
    let field_idents = &fields.iter().map(|f| &f.ident).collect::<Vec<_>>();
    let mut stmt_self_res_ret = &quote!{};
    let mut constructor = quote! [
            #ident { #( #field_idents: #temp_vars.unwrap(), )* }
    ];
    if let Some(PgToooT{ self_res_ret,pg_self_ident,..}) = wrap {
        constructor = quote!{ let #pg_self_ident = #constructor ; };
        stmt_self_res_ret = self_res_ret;
    } else {
        constructor = quote!{ std::result::Result::Ok(#constructor)};
    }
    quote! {
        let fields = match *_type.kind() {
            postgres_types::Kind::Composite(ref fields) => fields,
            _ => unreachable!(),
        };

        let mut buf = buf;
        let num_fields = postgres_types::private::read_be_i32(&mut buf)?;
        if num_fields as usize != fields.len() {
            return std::result::Result::Err(
                std::convert::Into::into(format!("invalid field count: {} vs {}", num_fields, fields.len())));
        }

        #(
            let mut #temp_vars = std::option::Option::None;
        )*

        for field in fields {
            let oid = postgres_types::private::read_be_i32(&mut buf)? as u32;
            if oid != field.type_().oid() {
                return std::result::Result::Err(std::convert::Into::into("unexpected OID"));
            }

            match field.name() {
                #(
                    #field_names => {
                        #temp_vars = std::option::Option::Some(
                            postgres_types::private::read_value(field.type_(), &mut buf)?);
                    }
                )*
                _ => unreachable!(),
            }
        }

        #constructor 
        #stmt_self_res_ret
    }
}
