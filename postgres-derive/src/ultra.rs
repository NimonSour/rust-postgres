use std::collections::BTreeMap;

use quote::quote;
use syn::{ Error, Expr, Type,Generics,Ident };


pub fn into_type(ident: &Ident, gen: &Generics ) -> Type {
    let (_,gen_ty,_) = gen.split_for_impl();
    syn::parse_quote!( #ident #gen_ty)
}


pub const CHAR_SET: [char;7] = ['}','{',']','[',')','(',','];

pub fn space_around_chars( mut s: String, char_set: &[char]) -> String {
    for c in char_set{
        s = s.replace(*c, &format!(" {c} "));
    }
    s
}

pub fn to_string_wide<T>(ty: &T) -> String 
where T: quote::ToTokens,
{

    let mut type_str = quote! {#ty}.to_string();
    type_str = space_around_chars(type_str, &CHAR_SET);
    format!(" {type_str} ")
}


pub fn includes<T,Y>(ty: &T, item: &Y) -> bool
where
    T: quote::ToTokens,
    Y: quote::ToTokens,
{   
    let type_str = to_string_wide(ty);
    let item = to_string_wide(item);
    type_str.contains(&item)
}

// we'll need this function to replace "Self" in generics 
// this is not needed now as Self in generics can;t be used in stable 
/*
pub fn replace<T, O, N>(ty: &T, old: &O, new: &N) -> Result<T,Error>
where
    T: syn::parse::Parse + quote::ToTokens,
    O: quote::ToTokens,
    N: quote::ToTokens,
{   
    let type_str = to_string_wide(&ty);
    let old = to_string_wide(&old);
    let new = format!(" {} ",quote!{#new}.to_string());
    let str_type = type_str.replace(&old, &new);
    if let Ok(ty) = syn::parse_str::<T>(&str_type) {
        return Ok(ty);
    }
    let msg = format!("Internal Processing Error. 'ultra::replace'. Could not parse &str to provided type! str_type - '{}'",str_type);
    // abort_call_site!(msg);
    Err(Error::new( proc_macro2::Span::call_site(), msg))
}
*/


pub mod turbofish {

    use proc_macro2::Span;
    use super::{Error};
    use syn::{ Path,Type,TypePath,PathArguments};

    /// this function will cover cases when the 'TypeGenerics::turbofish' fails
    /// if the type has a concrete type predefined 
    /// ```compile_fail
    ///  struct Bla<A,B>{..}
    ///  // B is String
    ///  impl<A> Bla <A,String> {..}
    ///           
    /// ```
    /// ```TypeGenerics::turbofish``` will return ```Bla::<A>```

    pub fn from_type_path(type_path: &TypePath) -> Result<TypePath,Error> {
        let mut segments = type_path.path.segments.clone();

        if let Some(mut pair) = segments.pop() {
            if let PathArguments::AngleBracketed(ref mut angle_bracketed) = pair.value_mut().arguments {
                angle_bracketed.colon2_token = Some(syn::Token![::]([Span::call_site(), Span::call_site()]));
                segments.push(pair.value().clone());
    
                let modified_path = Path {
                    leading_colon: type_path.path.leading_colon,
                    segments,
                };
                return Ok(TypePath {
                    qself: type_path.qself.clone(),
                    path: modified_path,
                });       
            } else {
                return Ok(type_path.clone());
            }
        }
        Err(Error::new_spanned(type_path, "Internal Processing Error. 'ultra::turbofish::from_type_path'.'syn::Type::Path' is empty."))
    }

    pub fn from_type(ty: &Type) -> Result<TypePath,Error> {
        if let Type::Path(type_path) = ty {
            from_type_path(type_path)
        } else {
            Err(Error::new_spanned(ty, "Internal Processing Error. 'ultra::turbofish::from_type'.expected 'syn::Type::Path' variant."))
        }
    }
}    



#[cfg(windows)]
const LINE_ENDING: &'static str = "\r\n";
#[cfg(not(windows))]
const LINE_ENDING: &'static str = "\n";

pub mod parser {
    use super::LINE_ENDING;


pub fn preceded_by(s: &str, pos: usize, target: &str ) -> Option<usize> {
    
    if !target.len() > pos {
        let targ_ch: Vec<char> = target.chars().rev().collect();
        let perc_ch: Vec<char> = s[..pos].chars().rev().take(targ_ch.len()).collect(); 
        if targ_ch == perc_ch {
            return Some(pos-target.len())
        } 
    }

    None
}

// pad(3,"")
fn pad(n: usize, s: &str) -> String {
    let space = " ".repeat(n);
    format!("{}{}",space,s)
} 


pub struct ActiveTextParser {
    pub open:      Option<String>,
    data:   Option<(usize,usize)>,
    index:                  usize,
}

impl  ActiveTextParser {

    pub fn new(index: usize) -> Self {
        Self {
            open: None,
            data: None,
            index,
        }
    }

    // Original 
    pub fn open_multy_line<'b>(&mut self,  s:&'b str ) -> Option<(&'b str,String)> {

        let mut ss = s;
        let len;
        if s.is_empty(){ return None; } else { len = s.len();}
        let mut work = String::new();

        if s.contains("/"){
            // Single Line
            if let Some(pos) = ss.find("//") {
                work = pad(2,&s[pos+2..]);
                ss = &s[..pos];
            }
            // Multy Line
            if let Some(pos) = ss.find("/*") {
                work = pad(2,&s[pos+2..]);
                ss = &s[..pos];
                self.open = Some("*/".into());
            }
        } 
        // Char (')
        if let Some(pos) = ss.find("'"){
            work = pad(1,&s[pos+1..]);
            ss = &s[..pos];
            self.open = Some("'".into());

        }
        // String Literal (")
        if let Some(mut pos) = ss.find("\"") {

            // if pos < index {
            let mut slf_len = 1;
            let mut open   = String::from("\"");
            
            // Byte String Literal (b")
            if let Some(new_pos) = preceded_by(ss,pos,"b") {
                pos = new_pos;
                slf_len = 2;
            }
            
            // Raw String Literal   (r#")
            else if let Some(new_pos) = preceded_by(ss,pos,"#") {
                let mut loc_new_pos = new_pos;
                let mut loc_slf_len = 2;
                let mut loc_open = String::from("\"#");
                loop {
                    if let Some(new_pos) = preceded_by(ss,loc_new_pos,"#"){
                        loc_new_pos = new_pos;
                        loc_slf_len += 1;
                        loc_open += "#";
                    } else { break; }
                }   
                if let Some(new_pos) = preceded_by(ss,loc_new_pos,"r") {
                    loc_new_pos = new_pos;
                    loc_slf_len += 1;

                    // RawByteStringLiteral (br#")
                    if let Some(new_pos) = preceded_by(ss,loc_new_pos,"b") { 
                        loc_new_pos = new_pos;
                        loc_slf_len += 1;
                    }
                    pos     = loc_new_pos;
                    slf_len = loc_slf_len;
                    open    = loc_open;
                }
            }
            work = pad(slf_len,&s[pos+slf_len..]);
            ss = &s[..pos];
            self.open = Some(open);
        }

        // possible lifetime catch block 
        if let Some(open) = &self.open {
            if open.eq("'"){
                let pos = ss.len();
                for (i,c) in (&s[(pos+1)..]).chars().enumerate(){
                    match c {
                        ' ' | ',' => {
                            self.open = Some("".into());
                            let (new_ss,new_w)  = s.split_at(pos +i);
                            ss = new_ss;
                            work = new_w.into();
                        },
                        '\'' => break,
                        _ => (),
                    }
                }
            }
        }

        if len == ss.len() { None } else { Some((ss, work)) }
    }

    pub fn close_multy_line<'b>( &mut self, s:&'b str, cap: &str ) -> Option<(String,&'b str)> {
        
        if let Some(mut pos) = s.find(cap){
            if cap == "\"" {
                loop {
                    if preceded_by(s,pos,r#"\"#).is_some(){
                        pos += 1;
                        if pos  < s.len(){
                            if let Some(new_pos) = s[pos..].find(cap){
                                pos += new_pos;
                            } else {return None;}
                        } else {return None;}
                    } else {break;}
                }
            }
            pos = pos + cap.len() ;
            self.open = None;
            return Some((pad(pos,""), &s[pos..]));
        }
        None
    }
    
    fn record(&mut self, (i,s): (usize,&str)) -> usize{
        let (len,total) = self.data.unwrap_or((0,0));
        self.data = Some((s.len(),total+len));

        (i*LINE_ENDING.len())+len+total
    } 

    pub fn parse ( &mut self,  (i,s):(usize, String)) -> (usize,String) {
        let index = self.record((i,&s));
        let mut work = s;
        let mut code = String::new();
        loop {
            if let Some(cap) = &self.open {
                if !cap.is_empty() { 

                    if let Some((c,w)) = 
                        self.close_multy_line(&work,&cap.clone()){
                        if w.is_empty(){
                            code += &c;
                            break;
                        } else {
                            code += &c;
                            work = w.into();
                        }   
                    } else { 
                        // if is not close than is w_space
                        code += &pad(work.len(),"");
                        break;
                    }
                } else { self.open = None; }
                
            } else {
                if let Some((c, w)) = self.open_multy_line(&work){

                    if self.open.is_none() {
                        code += c;
                        code += &pad(w.len(),"");
                        break;

                    } else {
                        code += c;
                        work  = w; 
                    }
                } else {
                    // if is not open than is code 
                    code += &work;
                    break;
                }
            }
        }
        (self.index + index,code)
    }
}
}


fn split_active_pasive_tokens( expr: &Expr ) -> BTreeMap<usize,(bool,String)> {

    let str_expr = quote!{#expr}.to_string();
    let mut atp = parser::ActiveTextParser::new(0);
    let (_,act_expr) = atp.parse((0,str_expr.clone()));

    let mut act = vec![];
    let mut pas = vec![];

    let mut switch = true;

    let mut loc = vec![];
    for (a,p) in act_expr.chars().zip(str_expr.chars()){
        // active 
        if a == p {
            // active cont
            if switch {
                loc.push(p);
            } else {
                // passive cont
                pas.push(loc.iter().collect::<String>());
                loc = vec![p];
                // switch
                switch = true;
            }
        } else {
        // passive
            // active cont
            if switch {
                act.push(loc.iter().collect::<String>());
                loc = vec![p];

                // switch
                switch = false;
            } else {
                //passive cont
                loc.push(p);
            }

        }
    }
    // check last 
    if !loc.is_empty() {
        if switch {
            act.push(loc.iter().collect::<String>());
        } else {
            pas.push(loc.iter().collect::<String>());
        }
    }

    // check first
    if act.len() > 0 && act[0].is_empty() {
        // if act[0].is_empty() {
            act.remove(0);
            switch = false;
        // }
    }

    act.reverse();
    pas.reverse();
    
    let mut col = BTreeMap::new();
    'l: loop {
        let a = act.pop();
        let p = pas.pop();
        // check the switch for first insert
        match (a, p) {

            (Some(a),Some(p)) => {
                // check the switch for first insert 
                if switch {
                    col.insert(col.len(),(true,a));
                    col.insert(col.len(),(false,p));
                } else {
                    col.insert(col.len(),(false,p));
                    col.insert(col.len(),(true,a));
                }
            },
            (Some(a),None)=> {col.insert(col.len(),(true,a));},
            (None,Some(p)) => {col.insert(col.len(),(false,p));},
            (None,None) => { break 'l ;},
        }
    }
    col
}




pub fn replace_self_( expr: &Expr, _self_: &Type ) -> Result<Expr,Error> {
    // if the Expr is Lit  return as it is 
    if let Expr::Lit(_) = expr {
        return Ok(expr.clone())
    }

    let _self_turbo = turbofish::from_type(_self_)?; 

    let old_turbo = &quote!{Self::}.to_string();
    let new_turbo = &format!(" {} ",quote!{#_self_turbo ::}.to_string());

    let old = &format!(" Self ");
    let new = &format!(" {} ",quote!{#_self_}.to_string());

    let mut col = split_active_pasive_tokens(&expr);
    let mut str_tokens = String::new();
    for (_,(active,s)) in col.iter_mut(){

        if *active {
            // replace Self
            *s = space_around_chars(s.clone(), &CHAR_SET);
            let new_s= s.replace(old_turbo,new_turbo);
            *s = new_s.replace(old,new);
        } 
        
        str_tokens += &s[..];
    }

    match syn::parse_str::<Expr>(&str_tokens) {
        Ok(new_expr) => Ok(new_expr),
        Err(_) => {
            let msg = format!("Internal Processing Error. 'ultra::replace'. Could not parse &str to `Expr` type! str - '{}'.",str_tokens);
            Err(Error::new_spanned(expr,msg))
        },
    }
     
} 

