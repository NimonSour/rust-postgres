use syn::{ AngleBracketedGenericArguments, Error, Expr, ExprLit, GenericArgument, Generics, Ident, Item, ItemImpl,  Lit, Meta, Path, PathArguments, PathSegment, Type, TypeParam, TypePath, TypeReference, parse_quote, Lifetime};
use quote::{format_ident,quote,ToTokens};
use proc_macro2::TokenStream;
use crate::{
    attribute::{ImplTrSql, Overrides},
    ultra::{self}

};

use std::fmt;



/*
user perspective                                     in code instances
(attributes)                         (processing)       (container)        (generating)
    
ToSql                                 TrSql::To                        tosql::expand_derive_tosql
from( From<T> for PgT )               ToooPgT      \                     /
                                                    \                   /
    
                                                  ImplTrSql<T:ToooPgToooT>
    
                                                    /                  \
FromSql                              TrSql::From   /                    \
to( From<PgT> for T )                PgToooT                         fromsql::expand_derive_fromsql


`TrSql`-  marker with some benefits 
`ToooPgT` and `PgToooT` - are just processing instances under  `ToooPgToooT`

*/


#[derive(Clone,Copy)]
pub enum TrSql{
    To,
    From,
}

impl TrSql {
    #[allow(non_snake_case)]
    pub const fn is_To(self) -> bool {
        matches!(self, TrSql::To)

    } 

    pub const fn attr_name(self) -> &'static str {
        match self {
            Self::To => "from",
            Self::From => "to",
        }
    }

    pub fn get_lifetime(&self) -> Lifetime {

        parse_quote!('a)
    }

}

impl fmt::Display for TrSql {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f,"{}",
            match self {
                TrSql::To => "ToSql",
                TrSql::From => "FromSql",
            }
        )
    }
}
impl std::ops::Not for TrSql {
    type Output = Self;
    fn not(self) -> Self::Output {
        match self {
            Self::To => Self::From,
            Self::From => Self::To,
        }
    }
}

impl From<&TrSql> for Type {
    fn from(s: &TrSql) -> Self { 
        let path: Path = s.into();
        parse_quote!{ #path} 
    }
}

impl From<&TrSql> for Path {
    fn from(s: &TrSql) -> Path{
        let ident: Ident = format_ident!("{s}");
        parse_quote!( postgres_types :: #ident)
    }
}

impl ToTokens for TrSql {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        Into::<Path>::into(self).to_tokens(tokens);
    }
}



#[derive(Clone)]
pub enum NameExpr {
    Str(Expr),
    Code(Expr),
}

impl NameExpr {

    pub fn is_str(&self) -> bool {
        match self {
            Self::Str(_)  => true,
            Self::Code(_) => false,
        }
    }

    pub fn get_expr(&self) -> &Expr {
        match self {
            Self::Str( expr) |
            Self::Code(expr) => {expr}
        }
    }
}

impl From<&Expr> for NameExpr {

    fn from(expr: &Expr) -> Self {
        match expr {
            Expr::Lit(ExprLit{lit: Lit::Str(_),..}) => { Self::Str(expr.clone()) },
            _ =>{ Self::Code(expr.clone()) }
        }
    }
}

impl From<String> for NameExpr {

    fn from(s: String) -> Self {
        let expr: &Expr = &parse_quote!{ #s };
        expr.into()
    }
}

impl ToTokens for NameExpr {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        self.get_expr().to_tokens(tokens);
    }
}



pub enum ParseResult<T> {
    FromTo(Option<T>),
    Invers,
    None,
}

pub trait ToooPgToooT 
where Self: Sized
{   
    const TRAIT: TrSql;

    fn init_from( tsc: TempStateCont ) -> Result<Self,Error>;

    fn get_pg_slf(&self) -> &Type;

    fn parse2_item_impl(ts: &TokenStream ) -> Result<Option<ItemImpl>,()> {

        if let Ok(Type::Path(TypePath{path,..})) = syn::parse2::<Type>(ts.clone()) {
            if let Some(PathSegment{ ident,..}) = path.segments.last() {
                if ident.eq("Self"){ return Ok(None) }
            }
        }

        // check first if is type there 
        if let Ok(Item::Impl(item_impl)) = syn::parse2::<syn::Item>(quote::quote!( impl #ts {})) {
            return Ok(Some(item_impl));
        } 

        Err(())
    }

    fn parse(item: &Meta, check_name: &Ident)->Result<ParseResult<Self>,Error> { 

        match item {
            Meta::List(syn::MetaList{path,tokens,..}) => {

            if path.is_ident(TrSql::attr_name(Self::TRAIT)) {

                match Self::parse2_item_impl(&tokens){
                    Ok(Some(item_impl))=> {
                        let op_item_impl = Self::try_init(&item_impl,check_name).map_err(|e| e)?;
                        return Ok(ParseResult::FromTo(Some(op_item_impl)))
                    },
                    Ok(None) => { return Ok(ParseResult::FromTo(None)); },
                    Err(()) => { return Err(Error::new_spanned(&path, error_parsing(Self::TRAIT))); }
                }
                    
                } else if path.is_ident(TrSql::attr_name(!Self::TRAIT)){
                    return Ok(ParseResult::Invers);
                } else {
                    return Err(Error::new_spanned(&path, "unknown attribute list"));
                }
            },
            _ => return Ok(ParseResult::None)
        };
    }


    fn into_impl_tr_sql(wrap: Option<Self>, mut self_: Type, mut overrides: Overrides) -> Result<ImplTrSql<Self>,Error> {

        let trait_ = Self::TRAIT;
        if let Some(wrap) = wrap {
            // !!!!!  self is pg_self
            self_ = wrap.get_pg_slf().clone();

            overrides.replace_self_(&self_).map_err(|e| e )?;
            let name = overrides.name_expr.clone().unwrap();
            Ok(ImplTrSql{ self_, name, trait_, overrides, wrap: Some(wrap) })
        } else { 
            // Note: we don't need to replace here as any 'Self' will be 'Self"
            // but for consistency we will replace to avoid any ambiguity in order to 
            // be able to count on this `concrete` type naming little convetion in the future

            // the same renaming has to happen at every 'level' overrides
            overrides.replace_self_(&self_).map_err(|e| e )?;
            let name = overrides.name_expr.clone().unwrap();

            Ok(ImplTrSql{ self_, name,trait_, overrides, wrap })
        }
    }


    fn try_init( item_impl: &ItemImpl, check_name:&Ident ) -> Result<Self,Error> {

        let error = |ty: &dyn ToTokens| Err(Error::new_spanned(ty, error_conv(Self::TRAIT)));

        let mut tsc = TempStateCont::try_from(item_impl,Self::TRAIT)?;

        let path_seg_trait = tsc.arg_trait.segments.last().unwrap();

        let (tr_ref,ref tr_path) = Self::args_to_ref_ty_path(&path_seg_trait.arguments)?;
        let (sf_ty_ref,ref sf_ty_path) = Self::check_ref_ty_path( &tsc.arg_self_ty )?;

        let ( slf, pg_slf);
        //          'from' ( ToSql )
        //   tr_path      sf_ty_path

        // TryFrom<&T>      for PgT
        // From<&T>         for PgT
        // TryInto<PgT>     for &T
        // Into<PgT>        for &T


        //          'to'    (FromSql)
        //   tr_path      sf_ty_path

        // TryFrom<&PgT>      for T
        // From<&PgT>         for T
        // TryInto<T>     for &PgT
        // Into<T>        for &PgT

        if  format_ident!{"TryFrom"}.eq(&path_seg_trait.ident) { tsc.is_try = true; } 
        else if format_ident!{"TryInto"}.eq(&path_seg_trait.ident) {
            tsc.is_try = true;
            tsc.is_into = true;
        } 
        else if format_ident!{"From"}.eq(&path_seg_trait.ident) {}
        else if format_ident!{"Into"}.eq(&path_seg_trait.ident) { tsc.is_into = true; } 
        else { return error(&path_seg_trait.ident ) }

        let to_sql = TrSql::is_To(Self::TRAIT);
        if tsc.is_into {
            tsc.is_ref = sf_ty_ref;
            if to_sql {slf = sf_ty_path} else { if !tr_ref {slf = tr_path} else { return error(tr_path)} };
            if to_sql {if !tr_ref { pg_slf = tr_path } else { return error(tr_path) }} else {pg_slf = sf_ty_path};

        } else {
            tsc.is_ref = tr_ref;
            if to_sql {slf = tr_path} else {if !sf_ty_ref {slf = sf_ty_path} else { return error(&sf_ty_path)}};
            if to_sql {if !sf_ty_ref { pg_slf = sf_ty_path } else { return error(&sf_ty_path)}} else { pg_slf = tr_path};
        }

        // check pg_self
        TempStateCont::check_name(pg_slf,check_name)?;
        // replace "Self" in generics 
        
        // we have all the data at this point to work with generics 
        add_bounds(&mut tsc.generics,pg_slf,Self::TRAIT);

        if !tsc.is_ref && to_sql {
            add_clone_constraint( &mut tsc.generics, slf);
        } 
        // add slfs
        tsc.slf = slf.clone();
        tsc.pg_slf = pg_slf.clone();

        Self::init_from(tsc.clone())
    }


    fn args_to_ref_ty_path( path_args: &PathArguments ) -> Result<(bool,Type), Error> {
        match path_args {
            PathArguments::AngleBracketed(AngleBracketedGenericArguments{args,..}) =>{
                // TryFrom<args> expecting one argument only
                if args.len() == 1 {
                    match args.first().unwrap() {
                        GenericArgument::Type(ty) => { return Self::check_ref_ty_path(ty); }
                        _ =>()
                    }
                }
            },
            _ => (),
        }
        return Err(Error::new_spanned(path_args, error_parsing(Self::TRAIT)))
    }


    fn check_ref_ty_path( ty: &Type) -> Result<(bool,Type), Error> {
        match ty {
            Type::Path(TypePath{..}) => { return Ok((false,ty.clone()))},
            Type::Reference(TypeReference{elem,..}) => {
                // just in case we'll need to work with Path extra check
                let r_ty = *elem.clone();
                if let Type::Path(TypePath{..}) = &r_ty {
                    return Ok((true,r_ty))
                }
            },
            _ => (),
        }  
        return Err(Error::new_spanned(ty, error_conv(Self::TRAIT)))
    }
}


impl ToooPgToooT for ToooPgT {
    const TRAIT: TrSql = TrSql::To;

    fn get_pg_slf(&self) -> &Type {
        &self.pg_slf
    }
    fn init_from( tsc: TempStateCont ) -> Result<Self,Error> {

        let decl_pg_self = tsc.get_self_pg_decl();
        let TempStateCont{ generics, pg_self_ident,slf, pg_slf,..} = tsc;
        
        Ok( Self { slf, pg_slf, generics, decl_pg_self, pg_self_ident })
    }


}


impl ToooPgToooT for PgToooT {
    const TRAIT: TrSql = TrSql::From;
    fn get_pg_slf(&self) -> &Type { &self.pg_slf }

    fn init_from( tsc: TempStateCont ) -> Result<Self,Error>{
        let self_res_ret = tsc.get_self_res_ret();
        let TempStateCont{ generics, pg_self_ident, slf, pg_slf,..} = tsc;

            Ok( Self { slf, pg_slf, generics, self_res_ret, pg_self_ident })
    }
}




#[derive(Clone)]
pub struct TempStateCont {
    pub generics: Generics,
    pub arg_trait: Path,
    pub arg_self_ty: Type,
    pub error: String,
    pub pg_self_ident: Ident,
    pub is_ref: bool,
    pub is_try:bool,
    pub is_into: bool,
    pub slf: Type,
    pub pg_slf: Type,
}


impl TempStateCont {

        //          'from' ( ToSql )
        //   tr_path      sf_ty_path

        // TryFrom<&T>      for PgT
        // From<&T>         for PgT
        // TryInto<PgT>     for &T
        // Into<PgT>        for &T


        //          'to'    (FromSql)
        //   tr_path      sf_ty_path

        // TryFrom<&PgT>      for T
        // From<&PgT>         for T
        // TryInto<T>     for &PgT
        // Into<T>        for &PgT
    fn check_name( pg_slf: &Type, name: &Ident) -> Result<(),Error> {
        match pg_slf {

            Type::Path(TypePath{qself,path}) => { 
                if let Some(syn::QSelf{ty,..}) = qself  {
                    // rec call
                    return Self::check_name(&**ty,name);
                } else {
                    if let Some(PathSegment{ident,..}) = path.segments.last(){
                        if ident.eq(name){
                            return Ok(())
                        }
                    }
                }

            },
            _ => (),
        }
        Err(Error::new_spanned(&pg_slf, "unknown type"))
    }

    fn create_error(item_impl: &ItemImpl ) -> String{
        // create a error string that will be raised when the future conversion fails to happen
        let mut item_impl_str = quote!{ #item_impl }.to_string();
        item_impl_str = item_impl_str.replace("{","");
        item_impl_str = item_impl_str.replace("}","");
        item_impl_str = item_impl_str.replace(" ","");
        item_impl_str += "{ .. }";
        format!("Conversion failed in `{item_impl_str}`!")
    }

    fn try_from( item_impl: &ItemImpl,sql: TrSql ) -> Result<Self,Error> {

        let error = Self::create_error(item_impl);

        // getting generics and paths  
        let ItemImpl{ generics,trait_,self_ty,..} = item_impl;

        let arg_trait = if let Some((None,path,..)) = trait_.clone(){ 
            path 
        } else { 
            return Err(Error::new_spanned(item_impl, error_parsing(sql))) 
        };
        
        let arg_self_ty = *self_ty.clone();
        let generics = generics.clone();
        let pg_self_ident = format_ident!("pg_self");
        let is_ref = false;
        let is_try = false;
        let is_into = false;
        let pg_slf: Type = parse_quote!( Self);
        Ok(Self{ generics, arg_trait, arg_self_ty, error, pg_self_ident, is_ref, is_try , is_into, slf:pg_slf.clone(),pg_slf})
    }

    fn get_self_pg_decl(&self)-> TokenStream {
        let Self{ error,pg_self_ident,slf,pg_slf,..} = self;
        let error = if self.is_try { quote!{ .map_err(|_|std::convert::Into::<std::boxed::Box<dyn std::error::Error + std::marker::Sync + std::marker::Send>>::into(#error))? }} else { quote!{}};
        let trt_into = if self.is_try { format_ident!{"TryInto"}} else {format_ident!{"Into"}};
        let met_into = if self.is_try { format_ident!{"try_into"}} else {format_ident!{"into"}};

        let (amp,clone) = if self.is_ref {(quote!{&}, quote!{})} else {(quote!{},quote!{.clone()})};

        quote![ let #pg_self_ident = < #amp #slf as ::std::convert:: #trt_into ::< #pg_slf > >:: #met_into ( self #clone ) #error ; ]
    }

    fn get_self_res_ret(&self)-> TokenStream {
        let Self{ error,pg_self_ident,slf,pg_slf,..} = self;
        let error = if self.is_try { quote!{ .map_err(|_|std::convert::Into::<std::boxed::Box<dyn std::error::Error + std::marker::Sync + std::marker::Send>>::into(#error))? }} else { quote!{}};
        let trt_into = if self.is_try { format_ident!{"TryInto"}} else {format_ident!{"Into"}};
        let met_into = if self.is_try { format_ident!{"try_into"}} else {format_ident!{"into"}};

        let amp = if self.is_ref {quote!{&}} else { quote!{} }; 
        quote![ std::result::Result::Ok( < #amp #pg_slf as ::std::convert:: #trt_into ::< #slf > >:: #met_into ( #amp #pg_self_ident ) #error ) ]
    }
}


pub struct ToooPgT {

    pub slf: Type,
    pub pg_slf: Type, 
    pub generics: Generics,
    pub decl_pg_self: TokenStream,
    pub pg_self_ident: Ident,
}


pub struct PgToooT {
    pub slf: Type,
    pub pg_slf: Type, 
    pub generics: Generics,
    pub self_res_ret: TokenStream,
    pub pg_self_ident: Ident,

}


/// add Generic restrictions to existing
/// parameters if not present
pub fn add_bounds(gen: &mut Generics, pg_slf: &Type, sql: TrSql ){

    let lifetime = &
        if !TrSql::is_To(sql){
            let lft = &sql.get_lifetime();
            gen.params.insert(0, parse_quote!(#lft));
            quote!{ < #lft > }
        } else { quote!{} };

    for  TypeParam{ident,bounds,..} in gen.type_params_mut(){
        if ultra::includes(pg_slf, ident){
            bounds.push(parse_quote!{ #sql #lifetime });
        }
    }

}

pub fn add_clone_constraint(gen: &mut Generics, ty: &Type ){
    gen.make_where_clause().predicates.push( parse_quote!( #ty : Clone ));
}



pub fn error_parsing( sql: TrSql ) -> String {
    let attr = sql.attr_name();
    let (t,pg_t) = if TrSql::is_To(sql){("T","PgT")} else {("PgT","T")}; 

    format!(
"
Invalid argument for `#[pstgres({attr}( .. ))]`! Expected whole trait implementation signature ( where clause included ):

             impl  <N> TryFrom< &{t}<N> > for {pg_t}<N>  {{..}} 

#[postgres({attr}( <N> TryFrom< &{t}<N> > for {pg_t}<N> ))]

This attribute will implement `{sql}` for T<N> (ex.`impl<N> {sql} for T<N> {{..}}`) where the role of `PgT<N>` is to be an iternal conversional type within, while the trait is implemented for `T`.

Note: 
    The macro can handle multiple implement-conversions where a special form of #[postgres({attr}(Self))] referring to as usual code expantion if needed. 

")
}


pub fn error_conv( sql: TrSql ) -> String {
    let attr = sql.attr_name();
    let (t,pg_t, s) = if TrSql::is_To(sql){("T","PgT","  ")} else {("PgT","T","")};
    let if_t_clone = if TrSql::is_To(sql){format!("`{sql}` will require `T` to implement `Clone`.")} else {"".to_string()};
    format!(
"
Expected conversion implementations for `#[pstgres({attr}( .. ))]` (when `{sql}`) are:

    TryFrom<&{t}>{s}for {pg_t}
    From<&{t}>   {s}for {pg_t}
    TryInto<{pg_t}> for &{t}
    Into<{pg_t}>    for &{t}

or the conversion may be implemented for the owned type instead: 

    TryFrom<{t}> {s}for {pg_t}
    From<{t}>    {s}for {pg_t}
    TryInto<{pg_t}> for {t}
    Into<{pg_t}>    for {t}

{}
",if_t_clone)
}


