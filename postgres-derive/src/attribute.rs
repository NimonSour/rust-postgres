use syn::punctuated::Punctuated;
use syn::{Attribute,DeriveInput, Error, Expr, ExprLit, Lit, Meta,Type, Token };
use proc_macro2::{Span};

use crate::case::{RenameRule, RENAME_RULES};
use crate::ultra::{replace_self_,into_type};
use crate::model::{TrSql,NameExpr,ParseResult as PResult,ToooPgToooT};


pub struct ImplTrSql<T: ToooPgToooT> {
    pub self_: Type,
    pub name: NameExpr,
    pub trait_: TrSql,
    pub overrides: Overrides, 
    pub wrap: Option<T>,
} 

impl <T: ToooPgToooT> ImplTrSql<T> {

    pub fn into_iter( input: &DeriveInput ) -> Result<Vec<Self>,Error> {
        let self_ = &into_type(&input.ident,&input.generics);
        let mut wraps = vec![];
        let mut overrides = Overrides::default();

        let nested = sort_attrs(&input.attrs,"postgres")?;
        for item in nested {

            match  T::parse(&item,&input.ident).map_err(|e|e)? {

                PResult::FromTo(op) => wraps.push(op),
                PResult::Invers => continue ,
                PResult::None => overrides.parse(&item)?,
            } 
        }
        // check
        overrides.check(input).map_err(|e| e)?;

        let mut col = vec![];
        for opw in wraps {
            col.push(T::into_impl_tr_sql( opw, self_.clone(), overrides.clone()).map_err(|e| e)?);
        }
        if col.is_empty() {
            col.push(T::into_impl_tr_sql( None, self_.clone(), overrides.clone()).map_err(|e| e)?);
        }

        Ok(col)

    }
}



#[derive(Clone)]
pub struct Overrides{
    pub name_expr: Option<NameExpr>,
    pub rename_all: Option<RenameRule>,
    pub transparent: bool,
    pub allow_mismatch: bool,
}

impl Default for Overrides {

    fn default() -> Self {
        Overrides {
            name_expr: None,
            rename_all: None,
            transparent: false,
            allow_mismatch: false,
        }
    }
}


impl Overrides {

    fn check_transparent(&self)-> Result<(),Error>{

        if (self.name_expr.is_some() || self.rename_all.is_some()) && self.transparent {
            return Err(Error::new(
                Span::call_site(),
            "#[postgres(transparent)] is not allowed with #[postgres(name = \"...\")] or #[postgres(rename_all = \"...\")]"))
        }
        Ok(()) 
    }
    fn check_cont_name(&mut self, input: &DeriveInput) -> Result<(),Error> {

        if self.name_expr.is_none() {
            self.name_expr = Some(input.ident.to_string().into());
        }
        Ok(())
    }

    fn check(&mut self, input: &DeriveInput) -> Result<(),Error> {
        // the order matters {
            self.check_transparent()?;
            self.check_cont_name(input)?;
        // }
        Ok(())
    }

    // for on container level from outside 
    pub fn parse(&mut self, item: &Meta ) -> Result<(),Error> {
        if !self.parse_cont(item)?{
            self.parse_level(item)
        } else {
            Ok(())
        }
    }

    pub fn extract(attrs: &[Attribute]) -> Result<Overrides, Error> {
        let mut overrides = Overrides::default();

        let nested = sort_attrs(attrs,"postgres")?;
        for item in nested {
            let _ = overrides.parse_level(&item)?;
        }
        Ok(overrides)
    }

    fn parse_cont(&mut self, item: &Meta ) -> Result<bool,Error> { 

        match item {
            Meta::NameValue(meta) => {
                if meta.path.is_ident("name"){
                    self.name_expr = Some(NameExpr::from(&meta.value));
                    return Ok(true)
                }
                else if meta.path.is_ident("rename_all"){
                    let value = match &meta.value {
                        Expr::Lit(ExprLit {
                            lit: Lit::Str(lit), ..
                        }) => lit.value(),
                        bad => {
                            return Err(Error::new_spanned(bad, "expected a string literal"))
                        }
                    };

                    let rename_rule = RenameRule::from_str(&value).ok_or_else(|| {
                        Error::new_spanned(
                            &meta.value,
                            format!(
                                "invalid rename_all rule, expected one of: {}",
                                RENAME_RULES
                                    .iter()
                                    .map(|rule| format!("\"{rule}\""))
                                    .collect::<Vec<_>>()
                                    .join(", ")
                            ),
                        )
                    })?;

                    self.rename_all = Some(rename_rule);
                    return Ok(true)
                } else {
                    return Ok(false)
                }
                
            },
            _ => return Ok(false),
        }
    }

    
    fn parse_level(&mut self, item: &Meta ) -> Result<(),Error> {

        match item {
                    Meta::NameValue(meta) => {
                        if meta.path.is_ident("name"){
                            self.name_expr = Some(NameExpr::from(&meta.value));

                            return Ok(());
                        }
                        else if meta.path.is_ident("rename_all"){
                            return Err(Error::new_spanned(
                                &meta.path,
                                "rename_all is a container attribute",
                            ));

                        } else {
                            return Err(Error::new_spanned(&meta.path, "unknown override"));
                        }
                    }
                    Meta::Path(path) => {
                        if path.is_ident("transparent") {
                            if self.allow_mismatch {
                                return Err(Error::new_spanned(
                                    path,
                                    "#[postgres(allow_mismatch)] is not allowed with #[postgres(transparent)]",
                                ));
                            }
                            self.transparent = true;
                            return Ok(());
                        } else if path.is_ident("allow_mismatch") {
                            if self.transparent {
                                return Err(Error::new_spanned(
                                    path,
                                    "#[postgres(transparent)] is not allowed with #[postgres(allow_mismatch)]",
                                ));
                            }
                            self.allow_mismatch = true;
                            return Ok(());
                        } else {
                            return Err(Error::new_spanned(path, "unknown override"));
                        }
                    },
                    bad => return Err(Error::new_spanned(bad, "unknown attribute")),
                }
    }

    pub fn replace_self_(&mut self, self_: &Type ) -> Result<(),Error>{

        if let Some(name_expr) = self.name_expr.as_mut() {
            if !name_expr.is_str(){
                let new_name_expr: NameExpr = (&replace_self_(name_expr.get_expr(),self_).map_err(|e| e)?).into();
                *name_expr = new_name_expr;
            }
        }
        Ok(())
    } 

}


pub fn sort_attrs( attrs: &[Attribute], name: &'static str ) -> Result<Vec<Meta>,Error> {
    let mut col = vec![]; 
    for attr in attrs {
        if !attr.path().is_ident(name) {
            continue;
        }
        let list = match &attr.meta {
            Meta::List(ref list) => list,
            bad => return Err(Error::new_spanned(bad, format!("expected a #[{name}(...)]"))),
        };
        col.extend(list.parse_args_with(Punctuated::<Meta, Token![,]>::parse_terminated)?.into_iter());
    }
    Ok(col)
}
