use proc_macro2::{TokenStream};
use quote::quote;
use std::iter;
use syn::{ Data, DataStruct, DeriveInput, Error, Fields, Ident };

use crate::accepts;
use crate::composites::Field;
use crate::enums::Variant;
use crate::attribute::{ImplTrSql};
use crate::model::{self,ToooPgT};

pub fn expand_derive_tosql(input: DeriveInput) -> Result<TokenStream, Error> {

    let mut out = vec![];
    for ImplTrSql::<ToooPgT> {
        self_,
        trait_,
        name,
        overrides, 
        wrap } in &ImplTrSql::<ToooPgT>::into_iter(&input)? {
        
        let wrap = wrap.as_ref();
        let (accepts_body, to_sql_body) = if overrides.transparent {
            match input.data {
                Data::Struct(DataStruct {
                    fields: Fields::Unnamed(ref fields),
                    ..
                }) if fields.unnamed.len() == 1 => {
                    let field = fields.unnamed.first().unwrap();

                    (accepts::transparent_body(field), transparent_body(wrap))
                }
                _ => {
                    return Err(Error::new_spanned(
                        input,
                        "#[postgres(transparent)] may only be applied to single field tuple structs",
                    ));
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
                        accepts::enum_body(name, &variants, overrides.allow_mismatch),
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
                        accepts::enum_body(name, &variants, overrides.allow_mismatch),
                        enum_body(&input.ident, &variants,wrap),
                    )
                }
                Data::Struct(DataStruct {
                    fields: Fields::Unnamed(ref fields),
                    ..
                }) if fields.unnamed.len() == 1 => {
                    let field = fields.unnamed.first().unwrap();

                    (accepts::domain_body(name, field), domain_body(wrap))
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
                        accepts::composite_body(name, trait_, &fields),
                        composite_body(&fields,wrap),
                    )
                }
                _ => {
                    return Err(Error::new_spanned(
                        input,
                        "#[derive(ToSql)] may only be applied to structs, single field tuple structs, and enums",
                    ));
                }
            }
        };

        out.push({

            // we will avoid mutating any global(per module) variables to avoid any future confusions 
            // so building fast a local

            let impl_sig = 
            if wrap.is_none(){
                let mut generics = input.generics.to_owned();
                model::add_bounds(&mut generics,self_,*trait_);
                let (impl_generics, _, where_clause) = generics.split_for_impl();
                quote! { #impl_generics #trait_ for #self_ #where_clause }
            } else {
                let ToooPgT{ generics,slf,.. } = wrap.as_ref().unwrap();
                let (impl_generics, _, where_clause) = generics.split_for_impl();
                quote! { #impl_generics #trait_ for #slf #where_clause }
            };
            impl_body( impl_sig,to_sql_body,accepts_body)
        });

    }

    Ok( quote!{ #(#out)* } )
}

fn transparent_body(wrap: Option<&ToooPgT>) -> TokenStream {
    let mut self_ident = quote!{self};
    let mut decl_pg_slf = &quote!{};

    if let Some(ToooPgT{decl_pg_self, pg_self_ident,..}) = wrap {
        decl_pg_slf = decl_pg_self;
        self_ident = quote!{ #pg_self_ident };
    }
    quote! {
        #decl_pg_slf
        postgres_types::ToSql::to_sql(& #self_ident .0, _type, buf)
    }
}   

fn enum_body(ident: &Ident, variants: &[Variant],wrap: Option<&ToooPgT>) -> TokenStream {
    let idents = iter::repeat(ident);
    let variant_idents = variants.iter().map(|v| &v.ident);
    let variant_names = variants.iter().map(|v| &v.name);

    let mut self_ident = quote!{self};
    let mut decl_pg_slf = &quote!{};
    if let Some(ToooPgT{decl_pg_self, pg_self_ident,..}) = wrap {
        decl_pg_slf = decl_pg_self;
        self_ident = quote!{ #pg_self_ident };
    }

    quote! {
        #decl_pg_slf
        let s = match * #self_ident {
            #(
                #idents::#variant_idents => #variant_names,
            )*
        };

        buf.extend_from_slice(s.as_bytes());
        std::result::Result::Ok(postgres_types::IsNull::No)
    }
}

fn domain_body(wrap: Option<&ToooPgT>) -> TokenStream {
    let mut self_ident = quote!{self};
    let mut decl_pg_slf = &quote!{};
    if let Some(ToooPgT{decl_pg_self, pg_self_ident,..}) = wrap {
        decl_pg_slf = decl_pg_self;
        self_ident = quote!{ #pg_self_ident };
    }
    quote! {
        #decl_pg_slf 
        let type_ = match *_type.kind() {
            postgres_types::Kind::Domain(ref type_) => type_,
            _ => unreachable!(),
        };

        postgres_types::ToSql::to_sql(& #self_ident .0, type_, buf)
    }
}

fn composite_body(fields: &[Field],wrap: Option<&ToooPgT>) -> TokenStream {
    let field_names = fields.iter().map(|f| &f.name);
    let field_idents = fields.iter().map(|f| &f.ident);
    let mut self_ident = quote!{self};
    let mut decl_pg_slf = &quote!{};
    if let Some(ToooPgT{decl_pg_self, pg_self_ident,..}) = wrap {
        decl_pg_slf = decl_pg_self;
        self_ident = quote!{ #pg_self_ident };
    }
    quote! {
        let fields = match *_type.kind() {
            postgres_types::Kind::Composite(ref fields) => fields,
            _ => unreachable!(),
        };

        buf.extend_from_slice(&(fields.len() as i32).to_be_bytes());

        #decl_pg_slf

        for field in fields {
            buf.extend_from_slice(&field.type_().oid().to_be_bytes());

            let base = buf.len();
            buf.extend_from_slice(&[0; 4]);
            let r = match field.name() {
                #(
                    #field_names => postgres_types::ToSql::to_sql(& #self_ident .#field_idents, field.type_(), buf),
                )*
                _ => unreachable!(),
            };

            let count = match r? {
                postgres_types::IsNull::Yes => -1,
                postgres_types::IsNull::No => {
                    let len = buf.len() - base - 4;
                    if len > i32::MAX as usize {
                        return std::result::Result::Err(
                            std::convert::Into::into("value too large to transmit"));
                    }
                    len as i32
                }
            };

            buf[base..base + 4].copy_from_slice(&count.to_be_bytes());
        }
        std::result::Result::Ok(postgres_types::IsNull::No)
    }
}


fn impl_body(impl_sig: TokenStream, to_sql_body: TokenStream, accepts_body: TokenStream ) -> TokenStream {

    quote! {
        impl #impl_sig {
            fn to_sql(&self,
                    _type: &postgres_types::Type,
                    buf: &mut postgres_types::private::BytesMut)
                    -> std::result::Result<postgres_types::IsNull,
                                            std::boxed::Box<dyn std::error::Error +
                                                            std::marker::Sync +
                                                            std::marker::Send>> {
                #to_sql_body
            }

            fn accepts(type_: &postgres_types::Type) -> bool {
                #accepts_body
            }

            postgres_types::to_sql_checked!();
        }
    }
}


