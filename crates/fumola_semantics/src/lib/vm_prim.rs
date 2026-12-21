use crate::adapton::AdaptonState;
use crate::value::{FastRandIter, Text, Value, Value_};
use crate::vm_types::{Active, Cont, DebugPrintLine, Interruption, Step};
use crate::{ToMotoko, adapton, nyi, type_mismatch_};
use fumola_syntax::ast::{CollectionFunction, FastRandIterFunction, HashMapFunction, PrimFunction};
use fumola_syntax::ast::{Inst, Literal, Pat};

use crate::type_mismatch;
use crate::vm_step::{cont_value, cont_value_, unit_step};
use fumola_syntax::shared::FastClone;
use im_rc::HashMap;
use std::collections::hash_map;
use std::hash::{Hash, Hasher};

pub fn geometric_pack(hash: u64) -> u64 {
    const CHUNK_BITS: u32 = 16;
    const K: u32 = 4;
    const FIELD_BITS: u32 = 6;
    let mut output = 0u64;
    for i in 0..K {
        let chunk = ((hash >> (i * CHUNK_BITS)) & 0xFFFF) as u16;
        let mut trial = chunk.trailing_zeros();
        if trial > CHUNK_BITS {
            trial = CHUNK_BITS;
        }
        output |= (trial as u64) << (i * FIELD_BITS);
    }
    output
}

pub fn geometric_levels<const K: usize>(hash: u64) -> u64 {
    const FIELD_BITS: u32 = 6; // enough for values up to 63
    let mut out = 0u64;
    for i in 0..K {
        // Derive independent-looking stream
        let h = hash.rotate_left((i as u32) * 13);
        // Geometric trial
        let level = h.trailing_zeros();
        out |= (level as u64) << (i as u32 * FIELD_BITS);
    }
    out
}

pub fn call_prim_function<A: Active>(
    active: &mut A,
    pf: &PrimFunction,
    targs: Option<Inst>,
    args: Value_,
) -> Result<Step, Interruption> {
    use PrimFunction::*;
    match pf {
        AdaptonScratch => {
            // Evaluate a thunk on a branch of the adapton state.
            //
            // The bracket is the same one `force` uses -- push a frame, swap
            // in the thunk's closure, step into its body -- with the state to
            // put back carried on the frame. See `FrameCont::Scratch`, whose
            // completion arm restores it.
            //
            // The argument arrives already evaluated, so unlike `force` this
            // needs no second frame to fetch the operand.
            if let Value::Thunk(thunk_body) = &*args {
                let saved = Box::new(active.adapton().clone());
                let env = active.env().fast_clone();
                let context = active.defs().active_ctx.clone();
                active.stack().push_front(crate::vm_types::stack::Frame {
                    context,
                    env,
                    cont: crate::vm_types::stack::FrameCont::Scratch(saved),
                    cont_prim_type: None,
                    source: fumola_syntax::ast::Source::Evaluation,
                });
                *active.env() = thunk_body.env.fast_clone();
                *active.ctx_id() = thunk_body.ctx.clone();
                crate::vm_step::exp_step(active, thunk_body.content.fast_clone())
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        ArrayPushBack => array::push_back(active, args),
        ArrayPopBack => array::pop_back(active, args),
        ArraySplitAt => array::split_at(active, args),
        ArraySlice => array::slice(active, args),
        ArrayConcat => array::concat(active, args),
        ArraySort => array::sort(active, args),
        PerfMode => {
            *active.cont() = Cont::Value_(Value::Bool(perf_mode()).into());
            Ok(Step {})
        }
        RssKb => {
            *active.cont() = Cont::Value_(Value::Nat(rss_kb().into()).into());
            Ok(Step {})
        }
        // (^ticket(1020)) each component of the Core state and of the graph: [(name, entries, bytes)]; the argument says
        // whether to measure bytes (each component written as JSON to a counter), else 0
        CoreSizes => {
            let bytes = matches!(&*args, Value::Bool(true));
            use crate::adapton::graphical::erased_size::json_len as jl;
            use fumola_syntax::shared::Share as _;
            let mut rows: Vec<(String, usize, usize)> = vec![];
            let (cells, iters) = active.store().sizes();
            let store_b = if bytes { jl(&*active.store()) } else { 0 };
            rows.push(("core.store".into(), cells, store_b));
            rows.push(("core.store.arrayIters".into(), iters, 0));
            let env_n = active.env().len();
            let env_b = if bytes { jl(&*active.env()) } else { 0 };
            rows.push(("core.env".into(), env_n, env_b));
            let st_n = active.stack().len();
            let st_b = if bytes { jl(&*active.stack()) } else { 0 };
            rows.push(("core.stack".into(), st_n, st_b));
            let dp_n = active.debug_print_out().len();
            let dp_b = if bytes {
                jl(&*active.debug_print_out())
            } else {
                0
            };
            rows.push(("core.debugPrintOut".into(), dp_n, dp_b));
            let mf_n = active.module_files().map.len();
            rows.push(("core.moduleFiles".into(), mf_n, 0));
            rows.extend(active.adapton().component_sizes(bytes));
            let out: crate::arr::Arr = rows
                .into_iter()
                .map(|(n, e, b)| {
                    Value::Tuple(crate::tup![
                        Value::Text(n.into()).share(),
                        Value::Nat(e.into()).share(),
                        Value::Nat(b.into()).share()
                    ])
                    .share()
                })
                .collect();
            *active.cont() = Cont::Value_(Value::Array(fumola_syntax::ast::Mut::Const, out).into());
            Ok(Step {})
        }
        ClockMicros => {
            crate::vm_jit::clock_tick();
            *active.cont() = Cont::Value_(Value::Nat(clock_micros().into()).into());
            Ok(Step {})
        }
        SymbolLevel => {
            if let Ok(symbol) = args.as_ref().into_sym_or(()) {
                //let level = geometric_levels::<4>(hash);
                let level = geometric_pack(symbol.as_ref().portable_hash());

                *active.cont() = Cont::Value_(Value::Nat(level.into()).into());
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        // The coercion the symbol-building operators already do, made
        // available on its own.
        //
        //    `` `x `` evaluates to a quoted AST, not to a symbol, and a quoted
        // `Id_` carries the position it was written at -- so two occurrences of
        // `` `x `` are different values, and `==` on them is false. Every
        // operator that builds a compound symbol calls `into_sym_or`, which
        // strips that position for exactly this reason, which is why
        // `` `x-`y == `x-`y `` is true while `` `x == `x `` is not.
        //
        //    Answers an option because not every value is a symbol; for a
        // quoted AST it always succeeds.
        IntoSymbol => {
            let v = match args.as_ref().into_sym_or(()) {
                Ok(symbol) => Value::Option(Value::Symbol(symbol).into()),
                Err(()) => Value::Null,
            };
            *active.cont() = cont_value(v);
            Ok(Step {})
        }
        SymbolPrintHash => {
            if let Ok(symbol) = args.as_ref().into_sym_or(()) {
                let hash = symbol.as_ref().portable_hash();
                *active.cont() = Cont::Value_(Value::Nat(hash.into()).into());
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        SymbolOfText => {
            if let Ok(text) = args.as_ref().into_text_or(()) {
                let symbol = crate::Shared::new(crate::value::Symbol::Id(fumola_syntax::ast::Id::new(text.to_string())));
                *active.cont() = cont_value(Value::Symbol(symbol));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        AdaptonGetAt => {
            let pair = args.into_tuple_or(type_mismatch_!(file!(), line!()))?;
            if pair.len() != 2 {
                type_mismatch!(file!(), line!())
            }
            let p = match pair[0].into_adapton_pointer_or(()) {
                Ok(p) => p,
                Err(()) => match pair[0].into_sym_or(()) {
                    Ok(s) => adapton::Space::Symbol(s),
                    Err(()) => type_mismatch!(file!(), line!()),
                },
            };
            let v = active.adapton().get_pointer_at(p, pair[1].clone())?;
            *active.cont() = Cont::Value_(v);
            Ok(Step {})
        }
        AdaptonCountVector => {
            let xs = active.adapton().count_vector_v8().into_iter()
                .map(|n| Value::Nat(n.into()).into()).collect();
            *active.cont() = cont_value(Value::Array(fumola_syntax::ast::Mut::Const, xs));
            Ok(Step {})
        }
        AdaptonResetStats => {
            active.adapton().reset_stats()?;
            *active.cont() = cont_value(Value::Unit);
            Ok(Step {})
        }
        AdaptonCheckpoint => {
            let Ok(root) = args.into_adapton_pointer_or(()) else { type_mismatch!(file!(), line!()) };
            let value = active.adapton().checkpoint(root)?;
            *active.cont() = Cont::Value_(value);
            Ok(Step {})
        }
        AdaptonTimeBegin => {
            if let Ok(label) = args.as_ref().into_text_or(()) {
                active.adapton().time_begin(label.to_string(), clock_micros());
                *active.cont() = cont_value(Value::Unit);
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        AdaptonTimeEnd => {
            if let Ok(label) = args.as_ref().into_text_or(()) {
                let us = active.adapton().time_end(label.to_string(), clock_micros())?;
                *active.cont() = cont_value(Value::Nat(us.into()));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        SymbolHash => {
            if let Ok(symbol) = args.as_ref().into_sym_or(()) {
                let mut hasher = hash_map::DefaultHasher::new();
                symbol.as_ref().hash(&mut hasher);
                let hash = hasher.finish();
                *active.cont() = Cont::Value_(Value::Nat(hash.into()).into());
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        WriteFile => match &*args {
            Value::Tuple(vs) => {
                if vs.len() != 2 {
                    type_mismatch!(file!(), line!())
                } else {
                    if let Ok(symbol) = vs[0].into_sym_or(()) {
                        if let Ok(text) = vs[1].into_text_or(()) {
                            active.output_files().insert(symbol.as_ref().clone(), text);
                            unit_step(active)
                        } else {
                            type_mismatch!(file!(), line!())
                        }
                    } else {
                        type_mismatch!(file!(), line!())
                    }
                }
            }
            _ => type_mismatch!(file!(), line!()),
        },
        AtSignVar(v) => nyi!(line!(), "call_prim_function({})", v),
        DebugPrint => match &*args {
            Value::Text(s) => {
                let schedule_choice = active.schedule_choice().clone();
                log::info!(
                    "DebugPrint: {:?}, {}:\n{:?}",
                    schedule_choice,
                    active.cont_source(),
                    s
                );

                active.debug_print_out().push_back(DebugPrintLine {
                    text: s.clone(),
                    schedule_choice,
                });
                unit_step(active)
            }
            v => {
                //let v = v.to_motoko()?;
                let txt = crate::format::format_pretty(v, 80);
                let schedule_choice = active.schedule_choice().clone();
                log::info!(
                    "DebugPrint: {:?}: {}:\n{:?}",
                    schedule_choice,
                    active.cont_source(),
                    txt
                );
                let schedule_choice = active.schedule_choice().clone();
                active.debug_print_out().push_back(DebugPrintLine {
                    text: crate::value::Text::from(txt),
                    schedule_choice,
                });
                unit_step(active)
            }
        },
        NatToText => match &*args {
            Value::Nat(n) => {
                *active.cont() = cont_value(Value::Text(format!("{}", n).into()));
                Ok(Step {})
            }
            v => {
                *active.cont() = cont_value(Value::Text(format!("{:?}", v).into()));
                Ok(Step {})
            }
        },
        // (^report(92), the demand's #fraction) a Nat as a Float, and a Float's floor as a Nat (0 below zero)
        NatToFloat => match &*args {
            Value::Nat(n) => {
                use num_traits::ToPrimitive;
                *active.cont() =
                    cont_value(Value::Float(n.to_f64().unwrap_or(f64::INFINITY).into()));
                Ok(Step {})
            }
            _ => type_mismatch!(file!(), line!()),
        },
        FloatToNat => match &*args {
            Value::Float(f) => {
                let x = f.0.floor();
                let n = if x.is_finite() && x > 0.0 {
                    num_bigint::BigUint::from(x as u64)
                } else {
                    num_bigint::BigUint::from(0u32)
                };
                *active.cont() = cont_value(Value::Nat(n));
                Ok(Step {})
            }
            _ => type_mismatch!(file!(), line!()),
        },
        ReifyValue => {
            use crate::value::ToMotoko;
            *active.cont() = cont_value(args.to_motoko().map_err(Interruption::ValueError)?);
            Ok(Step {})
        }
        ReflectValue => {
            *active.cont() = cont_value(args.to_rust::<Value>().map_err(Interruption::ValueError)?);
            Ok(Step {})
        }
        /*
        ReifyActive => {
            use crate::value::ToMotoko;
            *active.cont() = cont_value(active.to_motoko().map_err(Interruption::ValueError)?);
            Ok(Step {})
        }
        ReflectActive => {
            *active = args.to_rust::<Active>().map_err(Interruption::ValueError)?;
            Ok(Step {})
        } */
        Collection(cf) => call_collection_function(active, cf, targs, args),
        AdaptonReset => {
            // to do:
            // cases: (add some utils to Value impl)
            // - args.is_null() or args.is_unit() -- defaults to graphical
            // - args.is_variant_with_id("simple")
            // - args.is_variant_with_id("graphical")
            //
            let strategy = match args.as_ref() {
                Value::Unit => crate::adapton::Strategy::Graphical,
                Value::Variant(tag, _) => {
                    if tag.as_str() == "simple" {
                        crate::adapton::Strategy::Simple
                    } else if tag.as_str() == "graphical" {
                        crate::adapton::Strategy::Graphical
                    } else {
                        type_mismatch!(file!(), line!())
                    }
                }
                _ => type_mismatch!(file!(), line!()),
            };
            let r = active.adapton().reset(strategy)?.to_motoko()?;
            *active.cont() = cont_value(r);
            Ok(Step {})
        }
        AdaptonNow => {
            *active.cont() = cont_value(Value::AdaptonTime(active.adapton().now()));
            Ok(Step {})
        }
        // The counterpart of `adaptonReset`, which TAKES a mode: this one
        // answers with the mode the instance is actually running, in the same
        // `#simple` / `#graphical` spelling that reset accepts. A reader
        // outside the instance had no way to ask before, and remembering what
        // it last SET is a different question -- a reset moves the mode
        // without telling whoever is watching.
        AdaptonMode => {
            let tag = match active.adapton().strategy() {
                crate::adapton::Strategy::Simple => "simple",
                crate::adapton::Strategy::Graphical => "graphical",
            };
            *active.cont() = cont_value(Value::Variant(
                fumola_syntax::ast::Id::new(tag.to_string()),
                None,
            ));
            Ok(Step {})
        }
        AdaptonHere => {
            *active.cont() = cont_value(Value::AdaptonSpace(active.adapton().here()));
            Ok(Step {})
        }
        AdaptonSpace => {
            if let Ok(symbol) = args.into_sym_or(()) {
                *active.cont() = cont_value(Value::AdaptonSpace(adapton::Space::Symbol(symbol)));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        AdaptonTime => {
            if let Ok(symbol) = args.into_sym_or(()) {
                *active.cont() = cont_value(Value::AdaptonTime(adapton::Time::Symbol(symbol)));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        RustDebugText => {
            *active.cont() = cont_value(Value::Text(Text::new(format!("{:?}", args))));
            Ok(Step {})
        }
        AdaptonPointer => {
            if let Ok(space) = args.into_adapton_pointer_or(()) {
                *active.cont() = cont_value(Value::AdaptonPointer(space));
                Ok(Step {})
            } else if let Ok(symbol) = args.into_sym_or(()) {
                *active.cont() =
                    cont_value(Value::AdaptonPointer(adapton::Pointer::Symbol(symbol)));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        AdaptonPeek => {
            if let Ok(p) = args.into_adapton_pointer_or(()) {
                let ov = active.adapton().peek(p)?;
                let v = match ov {
                    None => Value::Null,
                    Some(v) => Value::Option(v),
                };
                *active.cont() = cont_value(v);
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        AdaptonPeekCell => {
            if let Ok(p) = args.into_adapton_pointer_or(()) {
                let v = active.adapton().peek_cell(p)?;
                *active.cont() = cont_value_(v);
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        AdaptonPeekHistory => {
            let events_value = active.adapton().peek_events()?;
            *active.cont() = cont_value_(events_value);
            Ok(Step {})
        }
        // ---- the history, and the diff, without leaving Rust ----------------------------
        //
        // `adaptonPeekHistory` above converts the whole history into Fumola values, which is
        // what a scene wants; these four are the other door, for measurement. See
        // `crate::adapton::diff` for what the difference costs.
        AdaptonHistory => {
            let history = active.adapton().history()?;
            *active.cont() = cont_value(Value::AdaptonHistory(crate::Shared::new(history)));
            Ok(Step {})
        }
        AdaptonHistoryNodeVals => {
            let history = args
                .as_ref()
                .into_adapton_history_or(type_mismatch_!(file!(), line!()))?;
            let node_vals = crate::adapton::diff::NodeVals::of_history(&history);
            *active.cont() = cont_value(Value::AdaptonNodeVals(crate::Shared::new(node_vals)));
            Ok(Step {})
        }
        AdaptonNodeValsSize => {
            let node_vals = args
                .as_ref()
                .into_adapton_node_vals_or(type_mismatch_!(file!(), line!()))?;
            *active.cont() = cont_value(Value::Nat(node_vals.size().into()));
            Ok(Step {})
        }
        AdaptonNodeValsDiff => {
            let pair = args.into_tuple_or(type_mismatch_!(file!(), line!()))?;
            if pair.len() != 2 {
                type_mismatch!(file!(), line!())
            }
            let left = pair[0]
                .as_ref()
                .into_adapton_node_vals_or(type_mismatch_!(file!(), line!()))?;
            let right = pair[1]
                .as_ref()
                .into_adapton_node_vals_or(type_mismatch_!(file!(), line!()))?;
            let c = crate::adapton::diff::diff(&left, &right);
            let nat = |n: usize| -> Value_ { crate::Shared::new(Value::Nat(n.into())) };
            let record = Value::object_from(
                [
                    ("left", nat(c.left)),
                    ("right", nat(c.right)),
                    ("onlyLeft", nat(c.only_left)),
                    ("onlyRight", nat(c.only_right)),
                    ("equal", nat(c.equal)),
                    ("notEqual", nat(c.not_equal)),
                    ("notEqualNewBody", nat(c.not_equal_new_body)),
                    ("notEqualSameBody", nat(c.not_equal_same_body)),
                    ("notEqualNonThunk", nat(c.not_equal_non_thunk)),
                ]
                .iter(),
            );
            *active.cont() = cont_value(record);
            Ok(Step {})
        }
        AdaptonPoke => {
            if let Ok(args) = args.into_tuple_or(()) {
                if args.len() == 2 {
                    let p = args[0].into_adapton_pointer_or(type_mismatch_!(file!(), line!()))?;
                    active.adapton().poke(p, None, args[1].clone())?;
                    *active.cont() = cont_value_(args[0].clone());
                    Ok(Step {})
                } else if args.len() == 3 {
                    nyi!(line!(), "adaptonPoke with a third argument")
                } else {
                    type_mismatch!(file!(), line!())
                }
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        ReifyCore => nyi!(line!(), "the reifyCore prim"),
        ReflectCore => nyi!(line!(), "the reflectCore prim"),
    }
}

fn call_collection_function<A: Active>(
    active: &mut A,
    cf: &CollectionFunction,
    targs: Option<Inst>,
    args: Value_,
) -> Result<Step, Interruption> {
    use CollectionFunction::*;
    match cf {
        HashMap(hmf) => call_hashmap_function(active, hmf, targs, args),
        FastRandIter(frif) => call_fastranditer_function(active, frif, targs, args),
    }
}

fn call_fastranditer_function<A: Active>(
    active: &mut A,
    frif: &FastRandIterFunction,
    targs: Option<Inst>,
    args: Value_,
) -> Result<Step, Interruption> {
    use FastRandIterFunction::*;
    match frif {
        New => collection::fastranditer::new(active, targs, args),
        Next => collection::fastranditer::next(active, args),
    }
}

fn call_hashmap_function<A: Active>(
    active: &mut A,
    hmf: &HashMapFunction,
    _targs: Option<Inst>,
    args: Value_,
) -> Result<Step, Interruption> {
    use HashMapFunction::*;
    match hmf {
        New => collection::hashmap::new(active, args),
        Put => collection::hashmap::put(active, args),
        Get => collection::hashmap::get(active, args),
        Remove => collection::hashmap::remove(active, args),
    }
}

mod collection {
    pub mod fastranditer {
        use super::super::*;
        use crate::value::Collection;
        use fumola_syntax::shared::Share;

        pub fn new<A: Active>(
            active: &mut A,
            _targs: Option<Inst>,
            v: Value_,
        ) -> Result<Step, Interruption> {
            if let Some(args) =
                crate::vm_match::pattern_matches_temps(&crate::vm_match::pattern::temps(2), v)
            {
                let size: Option<u32> = crate::vm_match::assert_value_is_option_u32(&args[0])?;
                let seed: u32 = crate::vm_match::assert_value_is_u32(&args[1])?;
                let ptr = active.alloc(
                    Value::Collection(Collection::FastRandIter(FastRandIter::new(size, seed)))
                        .share(),
                );
                *active.cont() = cont_value(Value::Opaque(ptr));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }

        pub fn next<A: Active>(active: &mut A, v: Value_) -> Result<Step, Interruption> {
            let ptr = crate::vm_match::assert_value_is_opaque_pointer(&v)?;
            match &*active.deref(&ptr)? {
                Value::Collection(Collection::FastRandIter(fri)) => {
                    let mut fri = fri.clone();
                    let n = match fri.next() {
                        Some(n) => Value::Option(n.share()),
                        None => Value::Null,
                    };
                    let i = Value::Collection(Collection::FastRandIter(fri));
                    active.store().mutate(ptr, i.share())?;
                    *active.cont() = cont_value(n);
                    Ok(Step {})
                }
                _ => type_mismatch!(file!(), line!()),
            }
        }
    }

    pub mod hashmap {
        use super::super::*;
        use crate::{Share, value::Collection};
        use fumola_syntax::shared::FastClone;

        pub fn new<A: Active>(active: &mut A, v: Value_) -> Result<Step, Interruption> {
            if let Some(_) = crate::vm_match::pattern_matches_temps(&Pat::Literal(Literal::Unit), v)
            {
                *active.cont() = cont_value(Value::Collection(Collection::HashMap(HashMap::new())));
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        pub fn put<A: Active>(active: &mut A, v: Value_) -> Result<Step, Interruption> {
            if let Some(args) =
                crate::vm_match::pattern_matches_temps(&crate::vm_match::pattern::temps(3), v)
            {
                let hm = &args[0];
                let k = &args[1];
                let v = &args[2];
                let (hm, old) = {
                    if let Value::Collection(Collection::HashMap(hm)) = &**hm {
                        let mut hm = hm.clone();
                        match hm.insert(k.fast_clone(), v.fast_clone()) {
                            None => (hm, Value::Null),
                            Some(old) => (hm, Value::Option(old)),
                        }
                    } else {
                        type_mismatch!(file!(), line!());
                    }
                };
                // Note for later: immutable map updates are adding extra overhead here
                // We could probably just tolerate this and use `Dynamic` values for performance-critical situations
                let hm = Value::Collection(Collection::HashMap(hm));
                let ret = Value::Tuple(crate::tup![hm.share(), old.share()]);
                *active.cont() = cont_value(ret);
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        pub fn get<A: Active>(active: &mut A, v: Value_) -> Result<Step, Interruption> {
            if let Some(args) =
                crate::vm_match::pattern_matches_temps(&crate::vm_match::pattern::temps(2), v)
            {
                let hm = &args[0];
                let k = &args[1];
                let ret = {
                    if let Value::Collection(Collection::HashMap(hm)) = &**hm {
                        match hm.get(k) {
                            None => Value::Null,
                            Some(v) => Value::Option(v.fast_clone()),
                        }
                    } else {
                        type_mismatch!(file!(), line!());
                    }
                };
                *active.cont() = cont_value(ret);
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
        pub fn remove<A: Active>(active: &mut A, v: Value_) -> Result<Step, Interruption> {
            if let Some(args) =
                crate::vm_match::pattern_matches_temps(&crate::vm_match::pattern::temps(2), v)
            {
                let hm = &args[0];
                let k = &args[1];
                let (hm, old) = {
                    if let Value::Collection(Collection::HashMap(hm)) = &**hm {
                        let mut hm = hm.clone();
                        match hm.remove(k) {
                            None => (hm, Value::Null),
                            Some(v) => (hm, Value::Option(v)),
                        }
                    } else {
                        type_mismatch!(file!(), line!());
                    }
                };
                let hm = Value::Collection(Collection::HashMap(hm));
                let ret = Value::Tuple(crate::tup![hm.share(), old.share()]);
                *active.cont() = cont_value(ret);
                Ok(Step {})
            } else {
                type_mismatch!(file!(), line!())
            }
        }
    }
}

/// Arrays as the persistent vectors they are (`im_rc::Vector`, a relaxed radix-balanced tree): pushing and popping at the
/// back, splitting, slicing and concatenating each cost O(log n) and share the rest, so a chunk of a sequence (Fumola#117) or a
/// subproblem of a sort (^ticket(990)) is cut and joined without copying. The sort is stable, by an order of its own (`cmp`
/// below: Nat, Int, booleans, symbols as far as Fumola orders them, and tuples of these, component by component; `<=` has
/// no booleans or tuples yet), so a chunk of (element, symbol) pairs sorts by its elements, its symbols breaking ties.
mod array {
    use super::*;
    use crate::value::usize_from_biguint;
    use fumola_syntax::shared::Share;
    use std::cmp::Ordering;

    fn args_n(args: Value_, n: usize) -> Option<Vec<Value_>> {
        crate::vm_match::pattern_matches_temps(&crate::vm_match::pattern::temps(n as u16), args)
    }
    fn index(v: &Value_) -> Result<usize, Interruption> {
        match v.get() {
            Value::Nat(n) => usize_from_biguint(&n),
            _ => type_mismatch!(file!(), line!()),
        }
    }
    fn answer<A: Active>(active: &mut A, v: Value) -> Result<Step, Interruption> {
        *active.cont() = cont_value(v);
        Ok(Step {})
    }

    pub fn push_back<A: Active>(active: &mut A, args: Value_) -> Result<Step, Interruption> {
        let a = args_n(args, 2).ok_or_else(|| type_mismatch_!(file!(), line!()))?;
        if let Value::Array(m, mut vs) = a[0].get() {
            vs.push_back(a[1].fast_clone());
            answer(active, Value::Array(m, vs))
        } else {
            type_mismatch!(file!(), line!())
        }
    }

    /// The array without its last element, and that element: `(rest, last)`; an empty array has none (index out of bounds),
    /// as `List.Edit.previous`, which asks only when there is one, expects.
    pub fn pop_back<A: Active>(active: &mut A, args: Value_) -> Result<Step, Interruption> {
        if let Value::Array(m, mut vs) = args.get() {
            let last = vs.pop_back().ok_or(Interruption::IndexOutOfBounds)?;
            answer(
                active,
                Value::Tuple(crate::tup![Value::Array(m, vs).share(), last]),
            )
        } else {
            type_mismatch!(file!(), line!())
        }
    }

    /// `(a, i)`: the first i elements, and the rest.
    pub fn split_at<A: Active>(active: &mut A, args: Value_) -> Result<Step, Interruption> {
        let a = args_n(args, 2).ok_or_else(|| type_mismatch_!(file!(), line!()))?;
        let i = index(&a[1])?;
        if let Value::Array(m, mut left) = a[0].get() {
            if i > left.len() {
                return Err(Interruption::IndexOutOfBounds);
            }
            let right = left.split_off(i);
            answer(
                active,
                Value::Tuple(crate::tup![
                    Value::Array(m.clone(), left).share(),
                    Value::Array(m, right).share()
                ]),
            )
        } else {
            type_mismatch!(file!(), line!())
        }
    }

    /// `(a, lo, hi)`: the elements from lo up to, not including, hi.
    pub fn slice<A: Active>(active: &mut A, args: Value_) -> Result<Step, Interruption> {
        let a = args_n(args, 3).ok_or_else(|| type_mismatch_!(file!(), line!()))?;
        let (lo, hi) = (index(&a[1])?, index(&a[2])?);
        if let Value::Array(m, mut vs) = a[0].get() {
            if lo > hi || hi > vs.len() {
                return Err(Interruption::IndexOutOfBounds);
            }
            let _ = vs.split_off(hi);
            let mid = vs.split_off(lo);
            answer(active, Value::Array(m, mid))
        } else {
            type_mismatch!(file!(), line!())
        }
    }

    /// `(a, b)`: a's elements, then b's.
    pub fn concat<A: Active>(active: &mut A, args: Value_) -> Result<Step, Interruption> {
        let a = args_n(args, 2).ok_or_else(|| type_mismatch_!(file!(), line!()))?;
        match (a[0].get(), a[1].get()) {
            (Value::Array(m, mut left), Value::Array(_, right)) => {
                left.append(right);
                answer(active, Value::Array(m, left))
            }
            _ => type_mismatch!(file!(), line!()),
        }
    }

    fn cmp(a: &Value, b: &Value) -> Option<Ordering> {
        match (a, b) {
            (Value::Nat(x), Value::Nat(y)) => Some(x.cmp(y)),
            (Value::Int(x), Value::Int(y)) => Some(x.cmp(y)),
            (Value::Bool(x), Value::Bool(y)) => Some(x.cmp(y)),
            (Value::Symbol(x), Value::Symbol(y)) => x.partial_cmp(y),
            (Value::Tuple(xs), Value::Tuple(ys)) => {
                for (x, y) in xs.iter().zip(ys.iter()) {
                    match cmp(&x.get(), &y.get())? {
                        Ordering::Equal => continue,
                        o => return Some(o),
                    }
                }
                Some(xs.len().cmp(&ys.len()))
            }
            _ => None,
        }
    }

    /// A stable merge sort that stops at the first pair `cmp` cannot order. (Not `slice::sort_by`: a comparator that
    /// answers `Equal` for such a pair is not a total order, and Rust's sorts may panic on one.)
    fn merge_sort(items: Vec<(Value, Value_)>) -> Option<Vec<(Value, Value_)>> {
        if items.len() <= 1 {
            return Some(items);
        }
        let mut left = items;
        let right = left.split_off(left.len() / 2);
        let (left, right) = (merge_sort(left)?, merge_sort(right)?);
        let mut out = Vec::with_capacity(left.len() + right.len());
        let (mut l, mut r) = (left.into_iter().peekable(), right.into_iter().peekable());
        while let (Some(x), Some(y)) = (l.peek(), r.peek()) {
            // the left one first when they are equal: stable
            if cmp(&x.0, &y.0)? != Ordering::Greater {
                out.push(l.next()?);
            } else {
                out.push(r.next()?);
            }
        }
        out.extend(l);
        out.extend(r);
        Some(out)
    }

    /// The array sorted, stably, by `cmp`'s order; two elements it cannot order (a Nat and a Bool, or two distinct
    /// `Id` symbols, which Fumola keeps incomparable) are a type mismatch.
    pub fn sort<A: Active>(active: &mut A, args: Value_) -> Result<Step, Interruption> {
        if let Value::Array(m, vs) = args.get() {
            let items: Vec<(Value, Value_)> =
                vs.iter().map(|v| (v.get(), v.fast_clone())).collect();
            match merge_sort(items) {
                Some(sorted) => answer(
                    active,
                    Value::Array(m, sorted.into_iter().map(|(_, v)| v).collect()),
                ),
                None => type_mismatch!(file!(), line!()),
            }
        } else {
            type_mismatch!(file!(), line!())
        }
    }
}

/// Microseconds since the first call (^ticket(1003)): a monotonic clock for benches; 0 in a browser's wasm, which has
/// no `Instant`. WASI has one (^ticket(1004): the runtime itself timed as Wasm, under wasmtime).
#[cfg(any(not(target_arch = "wasm32"), target_os = "wasi"))]
fn clock_micros() -> u64 {
    use std::sync::OnceLock;
    use std::time::Instant;
    static START: OnceLock<Instant> = OnceLock::new();
    START.get_or_init(Instant::now).elapsed().as_micros() as u64
}
#[cfg(all(target_arch = "wasm32", not(target_os = "wasi")))]
fn clock_micros() -> u64 {
    0
}

/// The process's resident memory now, in KiB, from /proc/self/statm (its second field, pages); 0 where it cannot be read.
pub fn rss_kb() -> u64 {
    // (^report(92), fair to every approach) memory freed but kept by the allocator handed back first, so the reading
    // is what is live, not what glibc held on to
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    {
        unsafe extern "C" {
            fn malloc_trim(pad: usize) -> i32;
        }
        unsafe {
            malloc_trim(0);
        }
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        if let Ok(s) = std::fs::read_to_string("/proc/self/statm") {
            if let Some(pages) = s
                .split_whitespace()
                .nth(1)
                .and_then(|x| x.parse::<u64>().ok())
            {
                return pages * 4;
            }
        }
    }
    0
}

/// Fumola's performance mode (^ticket(1019); Matthew, 2026-12-12: "an optimized (performance) mode for Fumola"): on when
/// FUMOLA_PERF=1, read once. The graph keeps no history, puts skip the double-use check, and the library's counters
/// (Counters.fumola, by `prim "perfMode"`) count nothing, so a timed run measures the graph, not its instruments.
pub fn perf_mode() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| {
        std::env::var("FUMOLA_PERF")
            .map(|v| v == "1")
            .unwrap_or(false)
    })
}
