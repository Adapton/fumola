use fumola::Error;
use fumola_semantics::{Interruption, Share, Value, Value_};

use im_rc::{HashMap, Vector};
use log::{debug, error, info, trace};

use fumola::state::State;
use fumola_parser::parser_types;
use fumola_semantics::format::{format_one_line, format_pretty, ToDoc};
use fumola_semantics::vm_types::{self, Active};

use rustyline::error::ReadlineError;
use rustyline::Editor;

use std::fs::{self, File};
use std::io::Write;
use std::path::Path;

use clap::{Parser, Subcommand};

pub type OurResult<X> = Result<X, OurError>;

impl From<()> for OurError {
    fn from(_: ()) -> Self {
        OurError::Unknown
    }
}

impl From<vm_types::Error> for OurError {
    fn from(err: vm_types::Error) -> Self {
        OurError::VM(err)
    }
}

impl From<parser_types::SyntaxError> for OurError {
    fn from(err: parser_types::SyntaxError) -> Self {
        OurError::Syntax(err)
    }
}

#[derive(Debug, Clone)]
pub enum OurError {
    Unknown,
    String(String),
    VM(vm_types::Error),
    Syntax(parser_types::SyntaxError),
    FileNotFound(String),
}

#[derive(Parser, Debug)]
#[command(version, about, long_about = None)]
pub struct CliOpt {
    /// Log at trace level, most verbose.
    #[arg(global = true, long)]
    pub log_trace: bool,
    /// Log at debug level, medium verbose.
    #[arg(global = true, long)]
    pub log_debug: bool,
    /// Do not log, except for warnings/errors.
    #[arg(global = true, long)]
    pub log_warn: bool,

    /// Import one or more module files
    #[arg(short, long, value_name = "FILE", num_args = 1.., action = clap::ArgAction::Append, global=true)]
    pub import: Vec<String>,

    #[command(subcommand)]
    pub command: CliCommand,
}

#[derive(Subcommand, Debug)]
pub enum CliCommand {
    Check {
        input: String,
    },
    Echo {
        input: String,
    },
    Format {
        input: String,
        #[arg(short)]
        width: usize,
    },
    Eval {
        #[arg(short, long)]
        step_limit: Option<usize>,

        input: String,
    },
    Repl {},
    Test {},
}

fn init_log(level_filter: log::LevelFilter) {
    use env_logger::{Builder, WriteStyle};
    let mut builder = Builder::new();
    builder
        .filter(None, level_filter)
        .write_style(WriteStyle::Always)
        .init();
}

fn main() -> OurResult<()> {
    info!("Starting...");
    let mut state = fumola::state::State::empty();
    let cli_opt = CliOpt::parse();
    info!("Init log...");
    init_log(
        match (cli_opt.log_trace, cli_opt.log_debug, cli_opt.log_warn) {
            (true, _, _) => log::LevelFilter::Trace,
            (_, true, _) => log::LevelFilter::Debug,
            (_, _, true) => log::LevelFilter::Warn,
            (_, _, _) => log::LevelFilter::Info,
        },
    );
    info!("Importing files: {:?}", cli_opt.import);
    for path in cli_opt.import.iter() {
        let file_content = read_file_if_exists(path);
        if let Some(file_content) = file_content {
            let res = state.set_module(None, path.clone(), file_content.as_str());
            if res.is_err() {
                return Err(OurError::String(format!("{:?}", res)));
            }
        } else {
            println!("Error: Import path not found: {:?}", path);
            return Err(OurError::FileNotFound(path.clone()));
        }
    }
    // If the library came in on --import, bind the prelude's helpers at the
    // top level, so that `get(`x)` means here what it means in a wasm host.
    //
    // Conditional on the prelude actually being among the imports: the CLI has
    // no library of its own, and `fumola eval` with no --import stays exactly
    // as it was. When the prelude *is* there, a failure to bind it is
    // reported rather than swallowed -- it would leave the session in the
    // confusing half-state this exists to remove.
    let prelude_imported = state
        .semantic_state
        .module_files()
        .map
        .keys()
        .any(|p| p.local_path.ends_with(fumola::prelude::PRELUDE_MODULE_SUFFIX));
    if prelude_imported {
        if let Err(e) = state.eval(&fumola::prelude::binding()) {
            return Err(OurError::String(format!(
                "could not bind the prelude from {}: {:?}",
                fumola::prelude::PRELUDE_MODULE_SUFFIX,
                e
            )));
        }
        info!(
            "Bound the prelude: {}.",
            fumola::prelude::PRELUDE_NAMES.join(", ")
        );
    }

    info!("{:?} ...", &cli_opt.command);
    let () = match cli_opt.command {
        CliCommand::Check { input } => {
            let _ = fumola::check::parse(&input)?;
            println!("check::parse: okay.");
        }
        CliCommand::Echo { input } => {
            let p = fumola::check::parse(&input)?;
            println!("{}", format_one_line(&p));
        }
        CliCommand::Format { input, width } => {
            let p = fumola_syntax::lexer::create_token_tree(&input)?;
            println!("{}", format_pretty(&p, width));
        }
        CliCommand::Eval { input, step_limit } => {
            // `--step-limit` used to be accepted and thrown away, which is
            // worse than not having it: the flag looked like it worked. It
            // now stops where it says, in chunks, reporting what it cost.
            //
            // Chunked rather than one bounded run, so the limit reads as a
            // budget per turn rather than a ceiling on the whole program.
            // Reaching it is not a failure -- the same program run without
            // the flag would have carried on -- so this says so and exits 0.
            let result = match step_limit {
                None => state.eval(&input),
                Some(limit) => {
                    let mut outcome = state.eval_limited(&input, limit);
                    let mut chunks = 1;
                    while matches!(
                        &outcome,
                        Err(Error::Interruption(Interruption::Limit(_)))
                    ) {
                        info!(
                            "Step limit reached after {} steps ({} chunk{}); continuing.",
                            state.steps_taken(),
                            chunks,
                            if chunks == 1 { "" } else { "s" }
                        );
                        chunks += 1;
                        outcome = state.resume_limited(limit);
                    }
                    info!("Took {} steps in {} chunks.", state.steps_taken(), chunks);
                    outcome
                }
            };
            post_eval(&mut state, result)
        }
        CliCommand::Repl {} => repl(&mut state),
        CliCommand::Test {} => test(&mut state),
    };
    Ok(())
}


fn test(state: &mut State) {
    let mut state_ = state.clone();

    let files = state_.semantic_state.module_files().map.clone();
    for (path, _file) in files.iter() {
        let res = state_.eval(format!("import _ \"{}\";", path.local_path).as_str());
        if let Ok(_) = res {
            info!("Imported {:?}", path.local_path);
        } else {
            error!("Could not import {:?}", path.local_path);
            std::process::exit(1);
        }
    }

    let tests = state_.semantic_state.test_suite.clone();
    let mut errors = 0;
    let mut passed = 0;
    let mut duplicates = 0;

    // WIP -- This was meant to avoid duplicate tests, but does not work currently
    //        to avoid re-doing the duplicates that arise because of symlinks we use in fumola code library.
    //        more investigation required. 2026-03-27.
    let mut test_func_defs = HashMap::new();
    let mut sorted_tests: Vector<_> = tests.iter().collect();
    sorted_tests.sort();
    for (test, ()) in sorted_tests.iter() {
        if !test_func_defs.contains_key(&test.function.function.exp) {
            test_func_defs.insert(test.function.function.exp.clone(), ());
            match test.dec_field.dec.0 {
                fumola_syntax::ast::Dec::Func(ref function) => {
                    let mut state__ = state_.clone(); // sandbox test
                                                      // shadow these names, to avoid ambiguity or typos below:
                    state__.semantic_state.clear_cont();

                    let res = state__
                        .semantic_state
                        .call_function_def(test.function.clone(), Value::Unit.share());

                    match res {
                        Ok(_) => {
                            if let Some(local_id) = &test.ctx.local_id {
                                info!(
                                    "✅ {}.{}.{}",
                                    test.file,
                                    //&defs.active_path.clone().unwrap(),
                                    format_one_line(local_id),
                                    format_one_line(&function.name)
                                );
                            } else {
                                info!(
                                    "✅ {}.{}",
                                    test.file,
                                    //&defs.active_path.clone().unwrap(),
                                    format_one_line(&function.name)
                                );
                            }
                            if false {
                                info!(
                                    "✅ {}/{:?}: {}: {}",
                                    test.defs.active_path.clone().unwrap(),
                                    test.ctx_id,
                                    test.dec_field.dec.1,
                                    format_one_line(&function.name)
                                );
                            };

                            passed += 1;
                        }
                        Err(error) => {
                            error!(
                                "❌ {}/{:?}: {}: {}",
                                test.file,
                                test.ctx_id,
                                test.dec_field.dec.1,
                                format_one_line(&function.name)
                            );
                            report_error(&mut state__, error.into());
                            errors += 1;
                        }
                    }
                }
                _ => {
                    errors += 1;
                    error!(
                        "Couldn't test non-function declaration. {}",
                        &test.dec_field.dec.1
                    )
                }
            }
        } else {
            duplicates += 1;
        }
    }
    info!(
        "{} Unique tests: {} passed and {} failed.",
        tests.len() - duplicates,
        passed,
        errors
    );
    if errors != 0 {
        std::process::exit(1);
    }
}

fn repl(state: &mut State) {
    let mut rl = Editor::<()>::new();
    if rl.load_history("history.txt").is_err() {
        println!("No previous history.");
    }
    loop {
        let readline = rl.readline("fumola> ");
        match readline {
            Ok(line) => {
                state.semantic_state.clear_cont();
                let result = state.eval(&line);
                post_eval(state, result);
                rl.add_history_entry(line.as_str());
            }
            Err(ReadlineError::Interrupted) => {
                println!("CTRL-C");
                break;
            }
            Err(ReadlineError::Eof) => {
                println!("CTRL-D");
                break;
            }
            Err(err) => {
                println!("Error: {:?}", err);
                break;
            }
        }
    }
    // A REPL that cannot save its history has still done its job; saying so
    // is better than stopping on the way out.
    if let Err(e) = rl.save_history("history.txt") {
        error!("could not save REPL history: {}", e);
    }
}

fn post_eval(state: &mut State, result: Result<Value_, Error>) {
    for line in state.semantic_state.debug_print_out.iter() {
        println!("{}", line.text.to_string())
    }
    state.semantic_state.debug_print_out = im_rc::vector::Vector::new();
    for (path, content) in state.semantic_state.output_files.iter() {
        let path_string = format_one_line(path).replace("`", "");
        if path_string.ends_with("fumola-func-listing")
            || path_string.ends_with("fumola-type-listing")
        {
            // By default, do not create these listing files.
            // TO DO -- add a CLI flag back to help (1) turn this feature on and
            // (2) give an explicit output path, not merely the original source path.

            if false {
                continue;
            };
        };
        let content = content.to_string();
        debug!(
            "writing file `{}` with \"{}\"",
            path_string,
            truncate_with_ellipsis(content.as_str(), 69)
        );
        // A program chose this path with `prim "writeFile"`. The filesystem
        // may refuse it -- a missing directory, no permission, a name it will
        // not take -- and that is the program's problem to hear about, not a
        // reason to stop the CLI where it stands.
        let content_to_write = expand_escapes(content.as_str());
        if let Err(e) = File::create(&path_string).and_then(|mut file| {
            file.write_all(content_to_write.to_string().as_bytes())?;
            file.flush()
        }) {
            error!("could not write file `{}`: {}", path_string, e);
        }
    }
    state.semantic_state.output_files = im_rc::hashmap::HashMap::new();

    inspect_result(state, result, 0)
}

fn inspect_result(state: &mut State, result: Result<Value_, fumola::Error>, depth: usize) {
    match result {
        Ok(v) => {
            println!("{}", fumola_semantics::format::format_(v.doc(), 80))
        }
        Err(fumola::Error::Interruption(fumola_semantics::Interruption::ModuleFileNotFound(
            path,
        ))) => {
            if depth > 0 {
                return report_error(state, Interruption::ModuleFileNotFound(path).into());
            }
            if let None = path.package_name {
                if let Some(content) = read_file_if_exists(&path.local_path) {
                    match state.set_module(
                        path.package_name.clone(),
                        path.local_path.clone(),
                        &content,
                    ) {
                        Err(e) => {
                            error!("Error: {:?}", e);
                            return;
                        }
                        Ok(()) => (),
                    }
                    let result = state.resume(format!("import {:?}", path.local_path).as_str());
                    inspect_result(state, result, depth + 1);
                } else {
                    report_error(state, Interruption::ModuleFileNotFound(path).into())
                }
            } else {
                report_error(state, Interruption::ModuleFileNotFound(path).into())
            }
        }
        Err(e) => report_error(state, e),
    }
}

fn truncate_debug<T: std::fmt::Debug>(value: &T, max_len: usize) -> String {
    let s = format!("{:?}", value);
    if s.chars().count() > max_len {
        s.chars().take(max_len).collect::<String>() + "..."
    } else {
        s
    }
}

fn report_error(state: &mut State, error: fumola::Error) {
    let cont = state.semantic_state.cont().clone();
    let cont_source = state.semantic_state.cont_source().clone();
    eprintln!("");
    // The sentence first, then the dump: a reader wants to know what happened
    // before they want the structure it happened in.
    error!("{}", error);
    debug!("{:?}", error);
    eprintln!("");

    eprintln!("Current continuation is");
    eprintln!(
        "[{:_>17}]: {}",
        &format!("{}", cont_source),
        // TO DO -- create ToDoc implementation for continuations,
        // to make them readable on the terminal during debugging.
        truncate_debug(&cont, 63)
    );
    if let Ok(stack) = state.semantic_state.agent_stack() {
        eprintln!("");
        let frames_len = stack.len();
        eprintln!("Non-empty stack ({} frames total):", frames_len);
        let mut frame_idx = 0;
        for frame in stack.iter() {
            eprintln!(
                "{:>3} [{:_>17}]: {}",
                frames_len - frame_idx,
                &format!("{}", &frame.source),
                truncate_debug(&frame.cont, 63)
            );
            frame_idx += 1;
        }
    } else {
        error!("(No stack available to print)\n{:?}", error);
    }
}

fn read_file_if_exists(path: &str) -> Option<String> {
    trace!("Checking for module file at path: {}", path);
    let path = Path::new(path);
    if path.exists() && path.is_file() {
        trace!("...Module file found.");
        let contents = fs::read_to_string(path).ok()?;
        Some(contents)
    } else {
        trace!("...Module file not found.");
        None
    }
}

fn truncate_with_ellipsis(s: &str, max_len: usize) -> String {
    if s.chars().count() <= max_len {
        s.to_string()
    } else if max_len <= 3 {
        // Not enough space for even one character plus ellipsis
        ".".repeat(max_len)
    } else {
        let truncated: String = s.chars().take(max_len - 3).collect();
        format!("{}...", truncated)
    }
}

fn expand_escapes(s: &str) -> String {
    let mut result = String::new();
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.peek() {
                Some('n') => {
                    result.push('\n');
                    chars.next();
                }
                Some('t') => {
                    result.push('\t');
                    chars.next();
                }
                Some('r') => {
                    result.push('\r');
                    chars.next();
                }
                Some('\\') => {
                    result.push('\\');
                    chars.next();
                }
                Some('"') => {
                    result.push('"');
                    chars.next();
                }
                Some('\'') => {
                    result.push('\'');
                    chars.next();
                }
                Some(other) => {
                    result.push('\\');
                    result.push(*other);
                    chars.next();
                }
                None => result.push('\\'),
            }
        } else {
            result.push(c);
        }
    }
    result
}
