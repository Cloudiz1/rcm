use std::env;
use std::fs;

mod util;
mod lexer;
mod parser;
mod analysis;
mod ssa;
mod ssa_new;
mod ralloc;
mod codegen;
mod asm;

fn main() {
    let args: Vec<String> = env::args().collect();
    if args.len() == 1 {
        println!("No target to compile.");
        std::process::exit(1);
    }

    let raw = fs::read_to_string(args[1].clone()).expect("Could not find target.\n");
    let lines = raw.lines().map(|x| x.trim().to_owned()).collect::<Vec<String>>();
    let mut tokenizer = lexer::Tokenizer::new(lines.clone(), args[1].clone()); 
    let Some(tokens) = tokenizer.tokenize() else {
        // TODO: actually lwk throw errors here
        // return Ok(());
        return;
    };

    // lexer::print_tokens(tokens.clone());

    let mut parser = parser::Parser::new(tokens, lines, args[1].clone());
    let Some((ast, mut expression_arena)) = parser.parse() else {
        // return Ok(());
        return;
    };

    let mut analyzer = analysis::Analyzer::new(&mut expression_arena);
    let (globals, types) = analyzer.analyze(&ast);

    // dbg!(&types);
    // parser::print_ast(&ast);
    // parser::print_expressions(&expression_arena);

    let mut ssa = ssa_new::SSABuilder::new(globals, expression_arena, types);
    let ir = ssa.gen_ir(ast);
    dbg!(ir);

    // let mut ssa = ssa::SSAGen::new(globals, expression_arena, types);
    // let ir = ssa.ir_gen(ast);

    // ssa::print_ids(&ir);
    // ssa::print_blocks(&ir);
    // ssa::print_misc(&ir);

    // let mut codegen = codegen::Codegen::new(&ir);
    // for &function in &ir.functions {
    //     codegen.create_block(function);
    // }
    //
    // codegen.create_block(ir.entry);
    // let blocks = codegen.get_blocks();
    // dbg!(&blocks);

    // let asm = asm::AsmGenerator::new()
    //     .create_asm(blocks);
    // // let dom_tree = ralloc::find_idoms(&ir);
}
