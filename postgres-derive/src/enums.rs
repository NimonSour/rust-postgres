use syn::{Error, Fields,Type, Ident};

use crate::{model::NameExpr,case::RenameRule, attribute::Overrides};

pub struct Variant {
    pub ident: Ident,
    pub name: NameExpr,
}

impl Variant {
    pub fn parse(self_: &Type, raw: &syn::Variant, rename_all: Option<RenameRule>) -> Result<Variant, Error> {
        match raw.fields {
            Fields::Unit => {}
            _ => {
                return Err(Error::new_spanned(
                    raw,
                    "non-C-like enums are not supported",
                ))
            }
        }
        let mut overrides = Overrides::extract(&raw.attrs)?;
        let _ = overrides.replace_self_(self_).map_err(|e|e)?;

        // variant level name override takes precendence over container level rename_all override
        let name = overrides.name_expr.unwrap_or_else(|| match rename_all {
            Some(rule) => rule.apply_to_field(&raw.ident.to_string()),
            None => raw.ident.to_string(),
        }.into());
        Ok(Variant {
            ident: raw.ident.clone(),
            name,
        })
    }
}
