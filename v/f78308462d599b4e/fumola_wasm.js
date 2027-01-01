/* @ts-self-types="./fumola_wasm.d.ts" */

/**
 * Drop a paused computation, leaving the instance idle.
 *
 * A host that stops resuming -- the user edited the program, or navigated
 * away -- would otherwise leave a continuation standing that the next
 * unlimited eval would refuse, since `eval_prog` asserts an idle agent.
 * @param {number} id
 * @returns {string}
 */
export function fumola_abandon(id) {
    let deferred1_0;
    let deferred1_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        wasm.fumola_abandon(retptr, id);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred1_0 = r0;
        deferred1_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred1_0, deferred1_1, 1);
    }
}

/**
 * Allocate a fresh instance id and realize a runtime for it.
 *
 * Ids are generative: duplicating a livelit should call this rather than
 * reusing the original's id, so that two livelits never share one runtime.
 * @returns {number}
 */
export function fumola_create() {
    const ret = wasm.fumola_create();
    return ret >>> 0;
}

/**
 * Bind `name` at the top level of the runtime named by `id` to a value given
 * as JSON, with no Fumola source in between: a host's values cross as values
 * (`json_in` says how JSON reads). A later program sees `name` as it sees a
 * top-level `let`. Answers `{"ok": true}`, or `ok: false` for an unknown
 * instance, a name a program could not write, or JSON with no reading.
 * @param {number} id
 * @param {string} name
 * @param {string} json
 * @returns {string}
 */
export function fumola_define_json(id, name, json) {
    let deferred4_0;
    let deferred4_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val3 = +id;
        let ptr0, len0, ptr1, len1;
        try {
            ptr0 = passStringToWasm0(name, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
            len0 = WASM_VECTOR_LEN;
            ptr1 = passStringToWasm0(json, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
            len1 = WASM_VECTOR_LEN;
        } catch (e) {
            if (ptr1) { wasm.__wbindgen_export(ptr1, len1 * 1, 1); }
            if (ptr0) { wasm.__wbindgen_export(ptr0, len0 * 1, 1); }
            throw e;
        }
        wasm.fumola_define_json(retptr, val3, ptr0, len0, ptr1, len1);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred4_0 = r0;
        deferred4_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred4_0, deferred4_1, 1);
    }
}

/**
 * Discard the runtime named by `id`.
 * @param {number} id
 */
export function fumola_drop(id) {
    wasm.fumola_drop(id);
}

/**
 * Ensure `id` names a runtime running `mode`, and say what happened.
 *
 * This is what the `fumola_new` livelit calls. It is idempotent on purpose:
 * a livelit re-expands on every edit, and asking for the mode an instance
 * already runs must not reset it -- a reset discards the execution history
 * that the put_force and eval livelits sharing this instance have built.
 *
 * Changing the mode of an existing instance does reset it, since that is
 * what asking for a different semantics means.
 *
 * The reset runs at the top level, never inside a force: a reset is an
 * editor operation and asking for one from inside a DCG computation is not
 * a meaningful request. Adapton refuses it with UnreachableForceEnd.
 * @param {number} id
 * @param {string} mode
 * @returns {string}
 */
export function fumola_ensure_mode(id, mode) {
    let deferred3_0;
    let deferred3_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val2 = +id;
        const ptr0 = passStringToWasm0(mode, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_ensure_mode(retptr, val2, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred3_0 = r0;
        deferred3_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred3_0, deferred3_1, 1);
    }
}

/**
 * Evaluate `program_text` against the runtime named by `id`, and return the
 * current result as JSON.
 *
 * On success: `{"ok": true, "tag": "<tag>", "value": <json>}`.
 * On failure: `{"ok": false, "error": "<message>"}`.
 *
 * The runtime is *not* rebuilt; the same persistent `State` is reused, so the
 * adapton store survives the edit.
 * Evaluate `program_text` as the body of a named thunk, which is what gives
 * an edit its incremental meaning: re-assigning the same name and forcing it
 * again reuses that thunk's execution history.
 *
 * The name distinguishes one thunk from another. Two programs sharing a
 * runtime must not share a name, or each would overwrite the other's thunk
 * and neither would keep its history.
 * @param {number} id
 * @param {string} thunk_name
 * @param {string} program_text
 * @returns {string}
 */
export function fumola_eval(id, thunk_name, program_text) {
    let deferred4_0;
    let deferred4_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val3 = +id;
        let ptr0, len0, ptr1, len1;
        try {
            ptr0 = passStringToWasm0(thunk_name, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
            len0 = WASM_VECTOR_LEN;
            ptr1 = passStringToWasm0(program_text, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
            len1 = WASM_VECTOR_LEN;
        } catch (e) {
            if (ptr1) { wasm.__wbindgen_export(ptr1, len1 * 1, 1); }
            if (ptr0) { wasm.__wbindgen_export(ptr0, len0 * 1, 1); }
            throw e;
        }
        wasm.fumola_eval(retptr, val3, ptr0, len0, ptr1, len1);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred4_0 = r0;
        deferred4_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred4_0, deferred4_1, 1);
    }
}

/**
 * Evaluate a program for its answer alone, leaving the instance untouched.
 *
 * Some programs are worth running and not worth keeping. Building a scene is
 * the case in hand: `generateSceneFullDemand` opens with `A.reset()`, so
 * asking for a scene from inside a session would wipe the graph that session
 * was about -- and the result runs to megabytes that would then sit in the
 * store for the rest of the instance's life.
 *
 * A `Core` is built from persistent structures, so the branch this runs on
 * shares everything with the original and costs about nothing to make. What
 * the program allocates hangs off the branch alone; when the branch is
 * dropped the allocation goes with it, and the instance never held the
 * dataset at any point.
 *
 * This is the editor's way of looking at a computation, like `peek`: it is
 * performed from outside, and it leaves no trace of having looked.
 * @param {number} id
 * @param {string} program_text
 * @returns {string}
 */
export function fumola_eval_scratch(id, program_text) {
    let deferred3_0;
    let deferred3_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val2 = +id;
        const ptr0 = passStringToWasm0(program_text, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_eval_scratch(retptr, val2, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred3_0 = r0;
        deferred3_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred3_0, deferred3_1, 1);
    }
}

/**
 * Evaluate `program_text` at the top level of the runtime named by `id`,
 * with no thunk around it.
 *
 * The wrapping that `fumola_eval` does is what gives an edit its incremental
 * meaning, but it also puts the program inside a `force`, and some adapton
 * operations cannot run there: `reset` clears the store the enclosing force
 * is still inside, and `peekForce` asserts. Those belong at the top level,
 * as do `import` and any binding meant to outlive the program that made it.
 *
 * The same runtime either way, so a program evaluated here is visible to one
 * evaluated in a thunk, and the two can be used together.
 * @param {number} id
 * @param {string} program_text
 * @returns {string}
 */
export function fumola_eval_top(id, program_text) {
    let deferred3_0;
    let deferred3_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val2 = +id;
        const ptr0 = passStringToWasm0(program_text, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_eval_top(retptr, val2, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred3_0 = r0;
        deferred3_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred3_0, deferred3_1, 1);
    }
}

/**
 * Evaluate at the top level, stopping after `steps` and reporting progress.
 *
 *    One synchronous call cannot say how far along it is, so a host that
 * wants to show progress has to be handed control back. This runs at most
 * `steps` steps and answers either the program's outcome or
 * `{"ok": true, "paused": true, "steps": n}`, which `fumola_resume`
 * continues from.
 *
 *    Paused work lives in the instance, not here. The continuation and the
 * stack are left standing -- `run` unwinds a scratch only for an
 * interruption that ends the computation, and a limit is deliberately not
 * one -- so the instance is mid-computation until it is resumed or
 * abandoned. `fumola_abandon` is how a host drops it.
 *
 *    Unlike `fumola_eval_top` this evaluates against the instance itself
 * rather than against a copy. A copy cannot be resumed: the next call would
 * have to find the same paused computation, and it would have been dropped
 * with the copy. So a program that fails here can leave the instance
 * altered, which is the cost of being resumable and the reason the
 * unlimited entry points still exist.
 * @param {number} id
 * @param {string} program_text
 * @param {number} steps
 * @returns {string}
 */
export function fumola_eval_top_limited(id, program_text, steps) {
    let deferred4_0;
    let deferred4_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val2 = +id;
        const val3 = +steps;
        const ptr0 = passStringToWasm0(program_text, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_eval_top_limited(retptr, val2, ptr0, len0, val3);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred4_0 = r0;
        deferred4_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred4_0, deferred4_1, 1);
    }
}

/**
 * `fumola_eval_top`, after binding each field of `bindings_json` (an object)
 * as `fumola_define_json` binds a name: a call's arguments cross as values,
 * and its text stays a few characters whatever their size, as in
 * `fumola_eval_top_with(id, "world(g, e)", JSON.stringify({ g, e }))`. The
 * bindings stay when the program succeeds, as its own top-level bindings do;
 * when it fails, the instance is as it was before, bindings and all.
 * @param {number} id
 * @param {string} program_text
 * @param {string} bindings_json
 * @returns {string}
 */
export function fumola_eval_top_with(id, program_text, bindings_json) {
    let deferred4_0;
    let deferred4_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val3 = +id;
        let ptr0, len0, ptr1, len1;
        try {
            ptr0 = passStringToWasm0(program_text, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
            len0 = WASM_VECTOR_LEN;
            ptr1 = passStringToWasm0(bindings_json, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
            len1 = WASM_VECTOR_LEN;
        } catch (e) {
            if (ptr1) { wasm.__wbindgen_export(ptr1, len1 * 1, 1); }
            if (ptr0) { wasm.__wbindgen_export(ptr0, len0 * 1, 1); }
            throw e;
        }
        wasm.fumola_eval_top_with(retptr, val3, ptr0, len0, ptr1, len1);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred4_0 = r0;
        deferred4_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred4_0, deferred4_1, 1);
    }
}

/**
 * Read the cell named by `symbol_json` in the runtime named by `id`, and
 * return its current value the same way `fumola_eval` does.
 *
 * This is the engine behind addressing Fumola's store from a Hazel program:
 * Hazel builds a symbol, and gets back whatever that name currently holds.
 *
 * `@` dereferences a pointer, not a symbol, so the symbol is converted
 * explicitly with `prim "adaptonPointer"`. (Fumola coerces implicitly where
 * a symbol is required, as `:=` does, but a read is not such a position.)
 * The read goes through `@` rather than `adaptonPeek` so that it records a
 * dependency, which is the point of reading from an incremental store.
 * @param {number} id
 * @param {string} symbol_json
 * @returns {string}
 */
export function fumola_get(id, symbol_json) {
    let deferred3_0;
    let deferred3_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const val2 = +id;
        const ptr0 = passStringToWasm0(symbol_json, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_get(retptr, val2, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred3_0 = r0;
        deferred3_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred3_0, deferred3_1, 1);
    }
}

/**
 * Whether sigma currently has an entry for `id`.
 * @param {number} id
 * @returns {boolean}
 */
export function fumola_has(id) {
    const ret = wasm.fumola_has(id);
    return ret !== 0;
}

/**
 * How many runtimes sigma currently holds. Exposed for tests and debugging.
 * @returns {number}
 */
export function fumola_instance_count() {
    const ret = wasm.fumola_instance_count();
    return ret >>> 0;
}

/**
 * The semantics `id` is running, or null if there is no such instance.
 * @param {number} id
 * @returns {string}
 */
export function fumola_mode(id) {
    let deferred1_0;
    let deferred1_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        wasm.fumola_mode(retptr, id);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred1_0 = r0;
        deferred1_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred1_0, deferred1_1, 1);
    }
}

/**
 * The source of one library module, by the path `fumola_modules` reports.
 * @param {string} path
 * @returns {string}
 */
export function fumola_module_source(path) {
    let deferred2_0;
    let deferred2_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const ptr0 = passStringToWasm0(path, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_module_source(retptr, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred2_0 = r0;
        deferred2_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred2_0, deferred2_1, 1);
    }
}

/**
 * Every module of the Fumola library, by the path an `import` uses.
 *
 * The text is already in this binary -- `build.rs` compiles it in -- so a
 * host can show the library without fetching anything further.
 * @returns {string}
 */
export function fumola_modules() {
    let deferred1_0;
    let deferred1_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        wasm.fumola_modules(retptr);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred1_0 = r0;
        deferred1_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred1_0, deferred1_1, 1);
    }
}

/**
 * `get_or_realize`: ensure `id` names a runtime, creating an empty one if it
 * does not. This is the reload path — a saved Hazel program may mention
 * `FumolaInstance 17` in a session whose sigma has no entry 17.
 *
 * Returns true if a new runtime was realized, false if one already existed.
 * A realized runtime starts with no execution history; the caller is expected
 * to re-evaluate the program text to restore the synchronization invariant
 * between the model's text and sigma(id).
 * @param {number} id
 * @returns {boolean}
 */
export function fumola_realize(id) {
    const ret = wasm.fumola_realize(id);
    return ret !== 0;
}

/**
 * Return an instance to how it was before anything ran: the library loaded,
 * the prelude bound, the semantics set, and nothing else.
 *
 * This is what "start from a clean state" has to mean. Clearing the adapton
 * store leaves every top-level binding from previous programs in place, so a
 * run still depends on the ones before it; restoring the pristine copy does
 * not.
 *
 * Returns true if the instance existed.
 * @param {number} id
 * @returns {boolean}
 */
export function fumola_reset(id) {
    const ret = wasm.fumola_reset(id);
    return ret !== 0;
}

/**
 * Continue a computation that `fumola_eval_top_limited` paused.
 *
 * Answers the same three shapes: a value, a pause, or an error. Resuming an
 * instance that is not paused answers whatever its standing continuation
 * evaluates to, which for an idle agent is its last value.
 * @param {number} id
 * @param {number} steps
 * @returns {string}
 */
export function fumola_resume(id, steps) {
    let deferred1_0;
    let deferred1_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        wasm.fumola_resume(retptr, id, steps);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred1_0 = r0;
        deferred1_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred1_0, deferred1_1, 1);
    }
}

/**
 * How many steps this runtime has taken, over its whole life.
 *
 * Exposed so that a measurement can check itself. Comparing the time two
 * evaluation modes take is only meaningful if they did the same work, and the
 * step count is how that is established -- but the chunked entry points are no
 * use for it, since setting a budget is exactly what makes a `do big` region
 * decline to run. So the count has to be readable after an unlimited eval.
 * @param {number} id
 * @returns {number}
 */
export function fumola_steps_taken(id) {
    const ret = wasm.fumola_steps_taken(id);
    return ret >>> 0;
}

/**
 * Exposed so a host can tell whether a name is usable before running
 * anything with it.
 * @param {string} source
 * @returns {string}
 */
export function fumola_symbol_of(source) {
    let deferred2_0;
    let deferred2_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const ptr0 = passStringToWasm0(source, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_symbol_of(retptr, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred2_0 = r0;
        deferred2_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred2_0, deferred2_1, 1);
    }
}

/**
 * Render a symbol, given as JSON, into the Fumola source text that denotes
 * it. Exposed so the Hazel side can check a symbol it built before using it.
 * @param {string} symbol_json
 * @returns {string}
 */
export function fumola_symbol_source(symbol_json) {
    let deferred2_0;
    let deferred2_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const ptr0 = passStringToWasm0(symbol_json, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_symbol_source(retptr, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred2_0 = r0;
        deferred2_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred2_0, deferred2_1, 1);
    }
}

/**
 * The token stream for `source`, as JSON, for a host that wants to highlight
 * Fumola without reimplementing its grammar.
 *
 * `{"ok": true, "tokens": [{"kind": ..., "start": ..., "len": ...}, ...]}`,
 * with byte offsets into `source`. A token the lexer cannot place is
 * reported as `unknown` rather than dropped, so the spans always tile.
 * @param {string} source
 * @returns {string}
 */
export function fumola_tokens(source) {
    let deferred2_0;
    let deferred2_1;
    try {
        const retptr = wasm.__wbindgen_add_to_stack_pointer(-16) >>> 0;
        const ptr0 = passStringToWasm0(source, wasm.__wbindgen_export2, wasm.__wbindgen_export3);
        const len0 = WASM_VECTOR_LEN;
        wasm.fumola_tokens(retptr, ptr0, len0);
        var r0 = getDataViewMemory0().getInt32(retptr + 4 * 0, true);
        var r1 = getDataViewMemory0().getInt32(retptr + 4 * 1, true);
        deferred2_0 = r0;
        deferred2_1 = r1;
        return getStringFromWasm0(r0, r1);
    } finally {
        wasm.__wbindgen_add_to_stack_pointer(16);
        wasm.__wbindgen_export(deferred2_0, deferred2_1, 1);
    }
}
function __wbg_get_imports() {
    const import0 = {
        __proto__: null,
        __wbindgen_init_externref_table: function() {
            const table = wasm.__wbindgen_externrefs;
            table.set(0, undefined);
            table.set(1024, undefined);
            table.set(1025, null);
            table.set(1026, true);
            table.set(1027, false);
        },
    };
    return {
        __proto__: null,
        "./fumola_wasm_bg.js": import0,
    };
}

let cachedDataViewMemory0 = null;
function getDataViewMemory0() {
    if (cachedDataViewMemory0 === null || cachedDataViewMemory0.buffer.detached === true || (cachedDataViewMemory0.buffer.detached === undefined && cachedDataViewMemory0.buffer !== wasm.memory.buffer)) {
        cachedDataViewMemory0 = new DataView(wasm.memory.buffer);
    }
    return cachedDataViewMemory0;
}

function getStringFromWasm0(ptr, len) {
    ptr = ptr >>> 0;
    if (len <= 12) {
        const mem = getUint8ArrayMemory0();
        const end = ptr + len;
        let str = '';
        let i = ptr;
        for (; i + 4 <= end; i += 4) {
            const a = mem[i], b = mem[i + 1], c = mem[i + 2], d = mem[i + 3];
            if ((a | b | c | d) > 0x7F) break;
            str += String.fromCharCode(a, b, c, d);
        }
        for (; i < end; i++) {
            if (mem[i] > 0x7F) break;
            str += String.fromCharCode(mem[i]);
        }
        if (i === end) return str;
    }
    return decodeText(getUint8ArrayMemory0().subarray(ptr, ptr + len));
}

let cachedUint8ArrayMemory0 = null;
function getUint8ArrayMemory0() {
    if (cachedUint8ArrayMemory0 === null || cachedUint8ArrayMemory0.byteLength === 0) {
        cachedUint8ArrayMemory0 = new Uint8Array(wasm.memory.buffer);
    }
    return cachedUint8ArrayMemory0;
}

function passStringToWasm0(arg, malloc, realloc) {
    if (realloc === undefined) {
        const buf = cachedTextEncoder.encode(arg);
        const ptr = malloc(buf.length, 1) >>> 0;
        getUint8ArrayMemory0().subarray(ptr, ptr + buf.length).set(buf);
        WASM_VECTOR_LEN = buf.length;
        return ptr;
    }

    let len = arg.length;
    let ptr = malloc(len, 1) >>> 0;

    const mem = getUint8ArrayMemory0();

    let offset = 0;

    for (; offset < len; offset++) {
        const code = arg.charCodeAt(offset);
        if (code > 0x7F) break;
        mem[ptr + offset] = code;
    }
    if (offset !== len) {
        if (offset !== 0) {
            arg = arg.slice(offset);
        }
        ptr = realloc(ptr, len, len = offset + arg.length * 3, 1) >>> 0;
        const view = getUint8ArrayMemory0().subarray(ptr + offset, ptr + len);
        const ret = cachedTextEncoder.encodeInto(arg, view);

        offset += ret.written;
        ptr = realloc(ptr, len, offset, 1) >>> 0;
    }

    WASM_VECTOR_LEN = offset;
    return ptr;
}

let cachedTextDecoder = new TextDecoder('utf-8', { ignoreBOM: true });
cachedTextDecoder.decode();
const MAX_SAFARI_DECODE_BYTES = 2146435072;
let numBytesDecoded = 0;
function decodeText(bytes) {
    numBytesDecoded += bytes.length;
    if (numBytesDecoded >= MAX_SAFARI_DECODE_BYTES) {
        cachedTextDecoder = new TextDecoder('utf-8', { ignoreBOM: true });
        cachedTextDecoder.decode();
        numBytesDecoded = bytes.length;
    }
    return cachedTextDecoder.decode(bytes);
}

const cachedTextEncoder = new TextEncoder();

if (!('encodeInto' in cachedTextEncoder)) {
    cachedTextEncoder.encodeInto = function (arg, view) {
        const buf = cachedTextEncoder.encode(arg);
        view.set(buf);
        return {
            read: arg.length,
            written: buf.length
        };
    };
}

let WASM_VECTOR_LEN = 0;

let wasmModule, wasmInstance, wasm;
function __wbg_finalize_init(instance, module) {
    wasmInstance = instance;
    wasm = instance.exports;
    wasmModule = module;
    cachedDataViewMemory0 = null;
    cachedUint8ArrayMemory0 = null;
    wasm.__wbindgen_start();
    return wasm;
}

async function __wbg_load(module, imports) {
    if (typeof Response === 'function' && module instanceof Response) {
        if (!module.ok) {
            throw new Error(`failed to fetch Wasm: ${module.status} ${module.statusText} fetching '${module.url}'`);
        }

        if (typeof WebAssembly.instantiateStreaming === 'function') {
            try {
                return await WebAssembly.instantiateStreaming(module, imports);
            } catch (e) {
                const validResponse = expectedResponseType(module.type);

                if (validResponse && module.headers.get('Content-Type') !== 'application/wasm') {
                    console.warn("`WebAssembly.instantiateStreaming` failed because your server does not serve Wasm with `application/wasm` MIME type. Falling back to `WebAssembly.instantiate` which is slower. Original error:\n", e);

                } else { throw e; }
            }
        }

        const bytes = await module.arrayBuffer();
        return await WebAssembly.instantiate(bytes, imports);
    } else {
        const instance = await WebAssembly.instantiate(module, imports);

        if (instance instanceof WebAssembly.Instance) {
            return { instance, module };
        } else {
            return instance;
        }
    }

    function expectedResponseType(type) {
        switch (type) {
            case 'basic': case 'cors': case 'default': return true;
        }
        return false;
    }
}

function initSync(module) {
    if (wasm !== undefined) return wasm;


    if (module !== undefined) {
        if (Object.getPrototypeOf(module) === Object.prototype) {
            ({module} = module)
        } else {
            console.warn('using deprecated parameters for `initSync()`; pass a single object instead')
        }
    }

    const imports = __wbg_get_imports();
    if (!(module instanceof WebAssembly.Module)) {
        module = new WebAssembly.Module(module);
    }
    const instance = new WebAssembly.Instance(module, imports);
    return __wbg_finalize_init(instance, module);
}

let __wbg_init_promise;
async function __wbg_init(module_or_path) {
    if (wasm !== undefined) return wasm;
    if (__wbg_init_promise === undefined) {
        __wbg_init_promise = __wbg_init_once(module_or_path);
        __wbg_init_promise.catch(() => { __wbg_init_promise = undefined; });
    }
    return __wbg_init_promise;
}

async function __wbg_init_once(module_or_path) {

    if (module_or_path !== undefined) {
        if (Object.getPrototypeOf(module_or_path) === Object.prototype) {
            ({module_or_path} = module_or_path)
        } else {
            console.warn('using deprecated parameters for the initialization function; pass a single object instead')
        }
    }

    if (module_or_path === undefined) {
        module_or_path = new URL('fumola_wasm_bg.wasm', import.meta.url);
    }
    const imports = __wbg_get_imports();

    if (typeof module_or_path === 'string' || (typeof Request === 'function' && module_or_path instanceof Request) || (typeof URL === 'function' && module_or_path instanceof URL)) {
        module_or_path = fetch(module_or_path);
    }

    const { instance, module } = await __wbg_load(await module_or_path, imports);

    return __wbg_finalize_init(instance, module);
}

export { initSync, __wbg_init as default };
