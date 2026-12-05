// Status-bar push INFRASTRUCTURE for switche ..
//
// This module deliberately knows nothing about *what* is being displayed. It owns:
//   - the cell cache, and the "dirty" bookkeeping
//   - batching .. a single tick flush sends the whole cache as ONE pipe message
//   - `force_resend()` .. re-send everything (switche restarted, unstick, etc)
//
// The actual cell content (nepali date today, battery later, ..) belongs to the app layer,
// .. see bin/krustyboard/sw_cells.rs .. which hands its per-tick `pump` fn to `start_ticker`.
//
// Why a cache: switche keeps only the last pushed value per key in memory, so re-sending
// .. everything is both cheap and the natural "catch up" path.


use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{LazyLock, RwLock};
use std::thread;
use std::time::Duration;

use serde_json::{json, Map, Value};
use windows::core::HSTRING;
use windows::Win32::Foundation::CloseHandle;
use windows::Win32::Storage::FileSystem::{
    CreateFileW, WriteFile, FILE_FLAGS_AND_ATTRIBUTES, FILE_GENERIC_WRITE, FILE_SHARE_WRITE, OPEN_EXISTING,
};


const STATUS_PIPE : &str = r"\\.\pipe\switche_status_pipe";

/// how often the pump runs and dirty cells get flushed
const TICK : Duration = Duration::from_secs (1);


struct Cell {
    text : String,
    tip  : Option <String>,
}


static CELLS : LazyLock <RwLock <HashMap <&'static str, Cell>>> = LazyLock::new (|| RwLock::new (HashMap::new()));
static DIRTY : AtomicBool = AtomicBool::new (false);


/// updates (or adds) one cell .. it is sent on the next tick, and only when it changed
pub fn set (key:&'static str, text:impl Into <String>, tip:Option <String>) {
    let cell = Cell { text: text.into(), tip };
    let mut cells = CELLS.write().unwrap();
    let changed = match cells.get (key) {
        Some (old) => old.text != cell.text || old.tip != cell.tip,
        None       => true,
    };
    if !changed { return }
    cells.insert (key, cell);
    DIRTY.store (true, Ordering::Release);
}


/// makes the next tick re-send every cached cell, changed or not .. (switche restarted, unstick etc)
pub fn force_resend () {
    DIRTY.store (true, Ordering::Release);
}


fn flush () {
    if !DIRTY.swap (false, Ordering::AcqRel) { return }
    let payload = {
        let cells = CELLS.read().unwrap();
        if cells.is_empty() { return }
        let mut map = Map::new();
        for (key, cell) in cells.iter() {
            let val = match &cell.tip {
                Some (tip) => json! ({ "text": cell.text, "tip": tip }),
                None       => Value::String (cell.text.clone()),
            };
            map.insert ( (*key).to_string(), val );
        }
        json! ({ "cells": map }) .to_string()
    };
    // if switche isn't listening (not running, or the pipe was momentarily busy), keep the batch
    // .. dirty so the next tick retries .. otherwise a startup push would just be lost
    if !send (&payload) {
        DIRTY.store (true, Ordering::Release);
    }
}


fn send (payload:&str) -> bool { unsafe {
    // switche not running is entirely normal .. there is simply nothing to do
    let Ok (pipe) = CreateFileW (
        &HSTRING::from (STATUS_PIPE),
        FILE_GENERIC_WRITE.0,
        FILE_SHARE_WRITE,
        None,
        OPEN_EXISTING,
        FILE_FLAGS_AND_ATTRIBUTES::default(),
        None,
    ) else { return false };

    let mut bytes_written = 0;
    let ok = WriteFile (pipe, Some (payload.as_bytes()), Some (&mut bytes_written), None) .is_ok();
    let _ = CloseHandle (pipe);
    ok
} }


/// starts the single status ticker .. call once at startup, with the app's per-tick pump
///
/// The pump is expected to (re)compute any poll-style cells via `set(..)` .. it runs every tick,
/// .. so implementations should be cheap (and can rely on `set` to ignore unchanged values).
pub fn start_status_pusher (pump: impl Fn () + Send + 'static) {
    thread::spawn (move || {
        loop {
            pump();
            flush();
            thread::sleep (TICK);
        }
    } );
}
