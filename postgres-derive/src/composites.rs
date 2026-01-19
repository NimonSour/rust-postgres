
use syn::{ Error, Ident, Type };

use crate::{model::NameExpr,case::RenameRule, attribute::Overrides};

pub struct Field {
    pub name: NameExpr,
    pub ident: Ident,
    pub type_: Type,
}

impl Field {
    pub fn parse(self_: &Type, raw: &syn::Field, rename_all: Option<RenameRule>) -> Result<Field, Error> {
        let mut overrides = Overrides::extract(&raw.attrs)?;
        overrides.replace_self_(self_).map_err(|e|e)?;

        let ident = raw.ident.as_ref().unwrap().clone();

        // field level name override takes precendence over container level rename_all override
        let name = match overrides.name_expr {
            Some(n) => n,
            None => {
                let name = ident.to_string();
                let stripped = name.strip_prefix("r#").map(String::from).unwrap_or(name);

                match rename_all {
                    Some(rule) => rule.apply_to_field(&stripped),
                    None => stripped,
                }.into()
            }
        };

        Ok(Field {
            name,
            ident,
            type_: raw.ty.clone(),
        })
    }
}


