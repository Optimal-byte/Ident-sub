use std::fmt::Display;

use proc_macro::TokenStream as TokenStream1;
use proc_macro2::{
    Group as Group2, Literal as Literal2, Span as Span2, TokenStream as TokenStream2,
    TokenTree as TokenTree2,
};

use quote::{format_ident, quote};

use syn::parse::{Parse, ParseStream};
use syn::spanned::Spanned;
use syn::{Expr, ExprLit, ExprRange, Ident, Lit, LitInt, RangeLimits, Token, parse_macro_input};

enum RepeatMode {
    Norm,
    Array,
    Tuple,
}

trait IterableLit: Display {
    fn to_tt(&self) -> TokenTree2;
}

impl IterableLit for u8 {
    fn to_tt(&self) -> TokenTree2 {
        TokenTree2::Literal(Literal2::byte_character(*self))
    }
}

impl IterableLit for i64 {
    fn to_tt(&self) -> TokenTree2 {
        TokenTree2::Literal(Literal2::i64_unsuffixed(*self))
    }
}

impl IterableLit for char {
    fn to_tt(&self) -> TokenTree2 {
        TokenTree2::Literal(Literal2::character(*self))
    }
}

struct MacroInput {
    main: TokenStream2,
    iters: Box<dyn Iterator<Item = Box<dyn IterableLit>>>,
    range_span: Span2,
    substitute: Option<Ident>,
    ident: Ident,
    mode_repeat: RepeatMode,
}

const CONFLICTING_TYPES: &'static str = "Start and end bounds have conflicting types";
const ONLY_LITS: &'static str =
    "Only literals (negative ints are not literals) are supported in range expressions";
const BCI_LITS: &'static str =
    "Only byte, char and int literals are supported in a range expression";

impl Parse for MacroInput {
    fn parse(input: ParseStream) -> syn::Result<Self> {
        let ident: Ident = input.parse()?;
        let _c1: Token![,] = input.parse()?;
        let substitute: Option<Ident> = input.parse()?;
        let _c2: Token![,] = input.parse()?;
        let range: ExprRange = input.parse()?;
        let _c3: Token![,] = input.parse()?;
        let type_s: LitInt = input.parse()?;
        let _semi: Token![;] = input.parse()?;
        let main: TokenStream2 = input.parse()?;

        let range_span = range.span();

        macro_rules! add_box_dyn {
            ($seq:expr) => {
                Box::new($seq.map(|e| Box::new(e) as Box<dyn IterableLit>))
            };
        }

        macro_rules! second_chk {
            ($range_sp:ident, $end_sp:ident, $p:pat => $extract:expr, $ed:ident, $dots:tt) => {
                add_box_dyn!($extract $dots match *$ed {
                    Expr::Lit(ExprLit { lit, ..}) => match lit {
                        $p => $extract,
                        _ => return Err(syn::Error::new($range_sp, CONFLICTING_TYPES)),
                    },
                    _ => return Err(syn::Error::new($end_sp, ONLY_LITS)),
                })
            };
        }

        macro_rules! construct_iter {
            ($range:ident, $range_type:tt) => {{
                let range_sp = $range.span();
                let start_sp = $range.start.span();
                let end_sp = $range.end.span();
                match ($range.start, $range.end) {
                    (Some(st), Some(ed)) => match *st {
                        Expr::Lit(ExprLit { lit, ..}) => match lit {
                            Lit::Byte(inner) => second_chk!(range_sp, end_sp, Lit::Byte(inner) => inner.value(), ed, $range_type),
                            Lit::Char(inner) => second_chk!(range_sp, end_sp, Lit::Char(inner) => inner.value(), ed, $range_type),
                            Lit::Int(inner) => second_chk!(range_sp, end_sp, Lit::Int(inner) => inner.base10_parse::<i64>()?, ed, $range_type),
                            _ => return Err(syn::Error::new(start_sp, BCI_LITS))
                        },
                        _ => return Err(syn::Error::new(start_sp, ONLY_LITS)),
                    },
                    (None, Some(ed)) => match *ed {
                        Expr::Lit(ExprLit { lit, ..}) => match lit {
                            Lit::Byte(inner) => add_box_dyn!(b'\0' $range_type inner.value()),
                            Lit::Char(inner) => add_box_dyn!('\0' $range_type inner.value()),
                            Lit::Int(inner) => add_box_dyn!(0 $range_type inner.base10_parse::<i64>()?),
                            _ => return Err(syn::Error::new(end_sp, BCI_LITS))
                        },
                        _ => return Err(syn::Error::new(end_sp, ONLY_LITS)),
                    },
                    (_, None) => return Err(syn::Error::new(end_sp, "Cannot have unbounded range!")),
                }
            }}
        }

        let iters: Box<dyn Iterator<Item = Box<dyn IterableLit>>> = match range.limits {
            RangeLimits::HalfOpen(_) => {
                construct_iter!(range, ..)
            }
            RangeLimits::Closed(_) => {
                construct_iter!(range, ..=)
            }
        };

        let mode_repeat = match type_s.base10_parse::<u8>()? {
            0 => RepeatMode::Norm,
            1 => RepeatMode::Array,
            2 => RepeatMode::Tuple,
            _ => {
                return Err(syn::Error::new(
                    type_s.span(),
                    "This argument indicates the mode of repetition.\n0: normal\n1: Array\n2: Tuple\nNumbers other than these are not accepted.",
                ));
            }
        };

        Ok(MacroInput {
            main,
            iters,
            range_span,
            substitute,
            ident,
            mode_repeat,
        })
    }
}

#[proc_macro]
pub fn format_substitute(input: TokenStream1) -> TokenStream1 {
    let MacroInput {
        main,
        iters,
        range_span,
        substitute,
        ident,
        mode_repeat,
    } = parse_macro_input!(input as MacroInput);

    let replaced = substitute
        .as_ref()
        .map(ToString::to_string)
        .unwrap_or(String::new());
    let ident_str = ident.to_string();

    let v = iters.map(|a| {
        let new_ident = format_ident!("{}{a}", ident);
        let mut rep = a.to_tt();
        rep.set_span(range_span);
        replace_marker_ident_ap(&replaced, rep, &ident_str, new_ident, main.clone())
    });

    match mode_repeat {
        RepeatMode::Norm => quote! {
            #(#v)*
        },
        RepeatMode::Array => quote! {
            [#(#v),*]
        },
        RepeatMode::Tuple => quote! {
            (#(#v),*)
        },
    }
    .into()
}

fn replace_marker_ident_ap(
    marker: &str,
    rep: TokenTree2,
    ident: &str,
    new_ident: Ident,
    ts: TokenStream2,
) -> TokenStream2 {
    ts.into_iter()
        .map(|tt| match tt {
            TokenTree2::Group(g) => {
                let delim = g.delimiter();
                let stream = g.stream();
                TokenTree2::Group(Group2::new(
                    delim,
                    replace_marker_ident_ap(marker, rep.clone(), ident, new_ident.clone(), stream),
                ))
            }
            TokenTree2::Ident(id) if id == marker => rep.clone(),
            TokenTree2::Ident(id) if id == ident => TokenTree2::Ident(new_ident.clone()),
            others => others,
        })
        .collect()
}
