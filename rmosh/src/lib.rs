pub mod compiler;
pub mod equal;
pub mod error;
pub mod fasl;
pub mod gc;
pub mod lexer;
pub mod lexer_iter;
#[cfg(feature = "nanbox")]
pub mod nanbox;
#[cfg(all(feature = "nanbox", target_arch = "x86_64", unix))]
pub mod nanbox_jit;
#[cfg(all(feature = "nanbox", target_arch = "x86_64", unix))]
pub mod nanbox_lower;
pub mod number_lexer;
pub mod number_lexer_iter;
pub mod numbers;
pub mod objects;
pub mod op;
pub mod ports;
pub mod procs;
pub mod procs_util;
pub mod psyntax;
pub mod reader_util;
pub mod regexp;
pub mod socket;
pub mod vm;

#[macro_use]
extern crate lalrpop_util;

lalrpop_mod!(
    #[allow(clippy::all)]
    pub reader); // synthesized by LALRPOP
lalrpop_mod!(
    #[allow(clippy::all)]
    pub number_reader); // synthesized by LALRPOP
