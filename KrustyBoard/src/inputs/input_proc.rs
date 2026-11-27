#![allow (non_camel_case_types)]

use std::{panic, thread};
use std::os::raw::c_int;
use std::sync::atomic::{Ordering, AtomicIsize, AtomicUsize, AtomicU32, AtomicU64};
use std::sync::mpsc::{sync_channel, SyncSender};
use std::sync::OnceLock;
use std::time::Instant;

use windows::core::BOOL;
use windows::Win32::Foundation::{LPARAM, LRESULT, WPARAM, GetLastError};
use windows::Win32::System::Threading::GetCurrentThreadId;
use windows::Win32::UI::WindowsAndMessaging::*;

use tracing::{info, error};

use crate::{ *, EvCbFn_T::* };


// this is used for identifying the fake keypresses we insert, so we don't process them in an infinite loop
// note that 0xFFC3D44F is from ahk, though ahk uses further complex variations on it to signal more things
//const FAKE_EXTRA_INFO: ULONG_PTR = 0x14C;
pub const KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO  : usize = 0xFFC3D44F;
pub const SWITCHE_INJECTED_IDENTIFIER_EXTRA_INFO : usize = 0x5317C7EE;      // switche's own injected identifier

pub const MSG_LOOP_KILL_MSG: u32 = WM_USER + 1;


pub const DBL_TAP_THRESH_MS_KEY  : u32 = 300;
pub const DBL_TAP_THRESH_MS_MBTN : u32 = 400;

pub const SRC_ID_MASK_KBD   : u64 = 1 << 63;
pub const SRC_ID_MASK_MOUSE : u64 = 1 << 62;


pub const AFQ_CAPACITY         : usize = 500;
pub const AFQ_EMERGENCY_THRESH : usize = 400;
// ^^ 80% capacity safeguard at which we remove OS hooks (to prevent blocking inputs)



#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
/// The directive on whether to continue OS event propagation upon an event-callback or combo-processing
pub enum EvProp_D {
    EvProp_Continue,
    EvProp_Stop,
    EvProp_Undet,
}
/// The directive included in a bindings callback entry that indicates whether to skip or proceed
/// with combo processing after it is done
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub enum ComboProc_D {
    ComboProc_Enable,
    ComboProc_Disable,
    ComboProc_Undet,
}
/// Directives on whether to continue with combo processing or OS event propagation upon a kbd-callback
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub struct EvProc_Ds {
    pub ev_prop_d    : EvProp_D,
    pub combo_proc_d : ComboProc_D,
}

impl EvProc_Ds {
    /// pure syntatic sugar to crate kbd-event-processin-directive slightly less verbosely
    pub fn new (ev_prop_d: EvProp_D, combo_proc_d: ComboProc_D) -> EvProc_Ds {
        EvProc_Ds { ev_prop_d, combo_proc_d, }
    }
}




/// The InputProcessor is a fully stand-alone instance with no dependencies on any other object instances.
/// As such, it is safe to grab and hold a ref to this instance when others (e.g KrustyState) are instantiating
/// This lets everyone use the iput-proc event-queue to push off tasks to (w/o having to call instance at runtime)
pub struct InputProcessor {

    /// the input bindings hold mapping for kbdkeys/mouse events to bound actions
    pub input_bindings : Bindings,

    /// handle returned by OS to the lower level kbd hook that we set (needed to unhook later)
    kbd_hook : AtomicIsize,
    /// handle returned by OS to the lower level mouse hook that we set (needed to unhook later)
    mouse_hook : AtomicIsize,
    /// handle to the input-processing thread (so we can send msg to stop it when desired)
    iproc_thread : AtomicU32,

    /// for queued callback types, send all input events (kbd/mouse) to same processing queue (w event args pre-packaged in it)
    input_af_queue : SyncSender <EvCbFn_QueuedProc_T>,
    /// queue depth and performance bookkeeping
    afq_cur_len      : AtomicUsize,
    afq_peak_len     : AtomicUsize,
    afq_peak_exec_us : AtomicU64,

    /// cached last-kbd-event (digest) .. used for setting is_repeat flag for kbd events
    last_kbd_event   : AtomicU64,
    /// cache only for key-press events .. used for setting is_dbl_tap flag for kbd keys
    last_press_event : AtomicU64,
    last_press_stamp : AtomicU32,
    /// and the same for mouse .. (needs to be separate from kbd since kbd key-repeats can interleave between mouse clicks)
    last_click_event : AtomicU64,
    last_click_stamp : AtomicU32,
}


impl InputProcessor {

    /// Creates or returns the singleton InputProcessor.
    /// (.. and when initializing, starts the mpsc channel for kbd/mouse event actions too)
    pub fn instance () -> &'static InputProcessor {

        static INSTANCE: OnceLock <&'static InputProcessor> = OnceLock::new();

        *INSTANCE .get_or_init ( || {

            // we'll create and spawn our channel for kbd and mouse queued events, and get it started
            // (we expect queue drained asap, but we'll keep excess slots as wheel-events on spin can get quite bursty)
            // the processor will hold the sender to this queue for everyone to clone/use
            // (the box-leak construction below is to allow sending metric counters into the worker thread w/o arc wraps etc)

            let (input_queue_sender, input_queue_receiver) = sync_channel::<EvCbFn_QueuedProc_T> (AFQ_CAPACITY);

            let iproc: &'static InputProcessor = Box::leak (Box::new (InputProcessor {
                input_bindings   : Bindings::new(),

                kbd_hook         : AtomicIsize::default(),
                mouse_hook       : AtomicIsize::default(),
                iproc_thread     : AtomicU32::default(),

                input_af_queue   : input_queue_sender,
                afq_cur_len      : AtomicUsize::default(),
                afq_peak_len     : AtomicUsize::default(),
                afq_peak_exec_us : AtomicU64::default(),

                last_kbd_event   : AtomicU64::default(),
                last_press_event : AtomicU64::default(),
                last_press_stamp : AtomicU32::default(),

                last_click_event : AtomicU64::default(),
                last_click_stamp : AtomicU32::default(),
            }));

            // now lets start our processing thread
            let (cur_len, peak_exec) = (&iproc.afq_cur_len, &iproc.afq_peak_exec_us);
            thread::spawn (move || {
                utils::win_set_thread_dpi_aware();
                // if this thread panics, we might potentially leave the pc unusable .. so we'd rather have the process quit
                let exec = || {
                    while let Ok(af) = input_queue_receiver.recv() {
                        cur_len.fetch_sub (1, Ordering::Relaxed);
                        let t0 = Instant::now();
                        af();
                        let elapsed_us = t0.elapsed().as_micros() as u64;
                        peak_exec.fetch_max (elapsed_us, Ordering::Relaxed);
                    }
                };
                if panic::catch_unwind ( || exec() ) .is_err() {
                    error! ("PANIC in Input Processor AF Queue thread .. we gonna quit!");
                    std::process::exit(1);
                }
            });

            iproc
        } )

    }


    /// caches kbd-ev in compact form, and returns whether the new and old values match (for key-repeat flagging)
    pub fn cache_kbd_event (&self, src_id:u64) -> bool {
        src_id == self.last_kbd_event .swap (src_id, Ordering::Relaxed)
    }

    /// caches kbd last_press_event/stamp and returns whether this is a double-tap event (matches last-press, ignoring releases)
    pub fn cache_last_press_event (&self, src_id:u64, cur_stamp:u32) -> bool {
        self.cache_last_input_event (src_id, cur_stamp, &self.last_press_event, &self.last_press_stamp, DBL_TAP_THRESH_MS_KEY)
    }
    /// caches mouse-btn last_press_event/stamp and returns whether this is a double-tap event (matches last-press, ignoring releases)
    pub fn cache_last_click_event (&self, src_id:u64, cur_stamp:u32) -> bool {
        self.cache_last_input_event (src_id, cur_stamp, &self.last_click_event, &self.last_click_stamp, DBL_TAP_THRESH_MS_MBTN)
    }
    fn cache_last_input_event (
        &self, src_id:u64, cur_stamp:u32, cached_event:&AtomicU64, cached_stamp:&AtomicU32, thresh_ms:u32
    ) -> bool {
        let last_press_id = cached_event .swap (src_id, Ordering::Relaxed);
        let last_stamp = cached_stamp .swap (cur_stamp, Ordering::Relaxed);
        let dt = cur_stamp - last_stamp;
        // for dbl-tap, it has to match last, be within threshold, but also with a small mandatory gap for debounce
        src_id == last_press_id  &&  dt < thresh_ms  &&  dt > 50
    }


    fn set_hook (
        hook_name: &str, hook_id: WINDOWS_HOOK_ID, hhook: &AtomicIsize,
        hook_proc: unsafe extern "system" fn (c_int, WPARAM, LPARAM) -> LRESULT,
    ) { unsafe {
        if let Ok(hh) = SetWindowsHookExW (hook_id, Some(hook_proc), None, 0) {
            info! ("hooking attempt ({}) .. succeeded!", hook_name);
            hhook.store (hh.0 as _, Ordering::SeqCst);
        } else {
            error! ("hooking attempt ({}) .. FAILED .. error code : {:?} !!", hook_name, GetLastError());
        }
    } }
    fn set_kbd_hook   (&self) { InputProcessor::set_hook ("kbd",   WH_KEYBOARD_LL, &self.kbd_hook,   kbd_proc); }
    fn set_mouse_hook (&self) { InputProcessor::set_hook ("mouse", WH_MOUSE_LL,    &self.mouse_hook, mouse_proc); }


    fn unset_hook (hhook: &AtomicIsize) -> bool {
        if HHOOK (hhook.load (Ordering::SeqCst) as _) != HHOOK::default() {
            if unsafe { UnhookWindowsHookEx ( HHOOK (hhook.load(Ordering::SeqCst) as _) ) }.is_ok() {
                hhook.store (HHOOK::default().0 as _, Ordering::SeqCst);
                info!("unhooking attempt .. succeeded!");
                return true
            }
            error!("unhooking attempt .. failed .. error code : {:?} !!", unsafe { GetLastError() });
        } else {
            info!("unhooking attempt .. no prior hook found !!");
        }
        false
    }
    fn unset_kbd_hook   (&self) -> bool { InputProcessor::unset_hook (&self.kbd_hook) }
    fn unset_mouse_hook (&self) -> bool { InputProcessor::unset_hook (&self.mouse_hook) }


    pub fn re_set_hooks (&'static self) {
        if self.are_hooks_set() {
            self.stop_input_processing();
        }
        self.begin_input_processing();
    }

    pub fn are_hooks_set (&'static self) -> bool {
        HHOOK (self.kbd_hook.load(Ordering::Relaxed) as _) != HHOOK::default()
            || HHOOK (self.mouse_hook.load(Ordering::Relaxed) as _) != HHOOK::default()
    }

    pub fn stop_input_processing (&'static self) { unsafe {
        // we'll unhook any prior hooks and signal prior input-processing thread to terminate
        self.unset_kbd_hook();
        self.unset_mouse_hook();
        let _ = PostThreadMessageW (self.iproc_thread.load(Ordering::Relaxed), MSG_LOOP_KILL_MSG, WPARAM::default(), LPARAM::default());
    } }


    /// Starts listening for bound input events.
    pub fn begin_input_processing (&'static self) {

        thread::spawn ( || unsafe {

            // we'll store the thread-id so we can send a message to kill the thread if need be later
            self.iproc_thread .store ( GetCurrentThreadId(), Ordering::Relaxed );

            // before starting to listen to events, lets set this thread dpi-aware (for rare cases we do direct processing upon callback)
            utils::win_set_thread_dpi_aware();

            // also, we might as well set the whole process higher priority, as we dont want lag in basic input processing
            //let _ = utils::win_set_cur_process_priority_high();
            let _ = utils::win_set_cur_thread_priority_high();
            // todo : ^^ check if can get away w simply increasing our thread priority
            // (^^ note that the hook callback is called in the context of the thread that set the hook)

            self.set_kbd_hook();
            self.set_mouse_hook();

            // to get around the issue of krusty kbd hook not getting events when qbar has focus if it was the last hook,
            // we started using a guard to ensure the last ll-kbd-hook is a different process than ours .. so we gotta kick it again
            utils::HookGuard::instance().guard();

            // win32 sends hook events to a thread with a 'message loop', but we dont create any windows,
            //  so we wont get any actual messages, so we can just leave a forever waiting GetMessage instead of setting up a msg-loop
            // .. basically while its waiting, the thread is awakened simply to call kbd hook (for an actual msg, itd awaken give the msg)
            let mut msg: MSG = MSG::default();
            while BOOL(0) != GetMessageW (&mut msg, None, 0, 0) {
                if msg.message == MSG_LOOP_KILL_MSG {
                    info! ("received kill-msg in input-processing thread .. terminating thread ..");
                    break
                }
            }

        } );

    }



    /// This can be used to directly send internal-events to the input processor .. <br>
    /// which will lookup bindings for the event, and if has queued cb-types, those will get sent to af-queue for in-order processing
    pub fn inject_fsc_event (&self, fsc:ComboHash, fsc_ev_t: FscEvent_T) {
        let event = Event {
            stamp: 0,
            injected: true,
            extra_info: KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO,
            dat: ( EventDat::fsc_event { fsc, fsc_ev_t } ),
        };
        let _ = self.proc_input_event (event);
    }
    pub fn inject_fgnd_event (&self, fgnd_hwnd: Hwnd) {
        let event = Event {
            stamp: 0,
            injected: true,
            extra_info: KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO,
            dat: ( EventDat::fgnd_event { fgnd_hwnd } ),
        };
        let _ = self.proc_input_event (event);
    }
    pub fn inject_sys_event (&self, sys_ev_t: SysEvent_T) {
        let event = Event {
            stamp: 0,
            injected: true,
            extra_info: KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO,
            dat: ( EventDat::sys_event { sys_ev_t } ),
        };
        let _ = self.proc_input_event (event);
    }
    pub fn inject_qbar_event (&self, cell: QbarCellId, qbar_ev_t: QbarCellEv_T) {
        let event = Event {
            stamp: 0,
            injected: true,
            extra_info: KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO,
            dat: ( EventDat::qbar_event { cell, qbar_ev_t } ),
        };
        let _ = self.proc_input_event (event);
    }



    /// Common input events processor .. <br>
    /// Both kbd and mouse events from hooks get packaged into an InputEvent and sent here for processing
    pub fn proc_input_event (&self, event:Event) -> EvProp_D {

        //tracing::debug! ("{:?}", event);

        use { EvProp_D::*, ComboProc_D::* };
        let mut ev_proc_ds = EvProc_Ds::new (EvProp_Continue, ComboProc_Enable);

        let bmk = BindingsMapKey::from_event(&event);
        let mut had_binding = false;

        // first route it through any per-key registered callbacks
        //if let Some(cbe) = self.input_bindings .borrow() .get (&bmk) {
        if let Some(cbe) = unsafe { & *self.input_bindings.as_ptr() } .get (&bmk) {
            // ^^ the borrow is fine too, but since we dont write at runtime, just direct usage should be fine (and faster)
            // .. further this direct deref means we can get by w/o having to clone the cbs to pass into thread/queue below
            // .. which again, we're ok with, given we expect no runtime updates to the bindings (so no worries about the cb ref's lifetime)
            had_binding = true;
            ev_proc_ds = cbe.ev_proc_ds;
            match &cbe.cb {
                EvCbFn_Inline(cb)  => {
                    let epds = cb(event);
                    if ev_proc_ds.ev_prop_d == EvProp_Undet { ev_proc_ds = epds; }
                }
                EvCbFn_Spawned(cb) => {
                    thread::spawn (move || cb(event));
                }
                EvCbFn_Queued(cb) => {
                    self.afq_send ( Box::new ( move || cb(event) ) );
                }
            }
        }

        // if combo_proc for this event is already disabled, we can return early .. (else we'll go through combo processing)
        if ev_proc_ds.combo_proc_d != ComboProc_Enable {
            return ev_proc_ds.ev_prop_d
        }

        let cm = CombosMap::instance();
        if let EventDat::key_event {key, ..} = event.dat {
            // we'll let injected events pass through (both kdn/kup) .. note that modifier keys already dealt w injected events above
            if event.injected { return EvProp_Continue }
            // if its not in the combo-proc handled-keys whitelist, we should just let it pass through
            // (whitelist coz unknown apps (incl switche) send unknown keys for valid reasons, and they should passthrough)
            if !cm.check_if_handled_key (&key) { return EvProp_Continue }
        }
        else if let EventDat::qbar_event {..} = event.dat {
            // qbar events are always combo-processed, so we just let it pass through to combo-proc
        }
        else if let EventDat::fsc_event {..} = event.dat {
            // fsc events should also always be sent for combo proc (so can set combos on them w/o needing bindings)
        }
        else {
            // for non-key, non-qbar events (mouse btn/wheel/move), we want to allow combo proc only for those that have binding entries registered ..
            // .. and therefore have combo-proc directives specified in the binding .. this is 'friendlier' as w/o explicitly
            // .. configuring the bindings, btns etc wont auto get combo-searched in a potentially unpopulated table)
            // note that we're not rejecting injected events here, as looks like x1/x2 mbtns come as injected, (at least in MX mouse)
            if !had_binding { return EvProp_Continue }
        }

        // if we got this far, we can queue this up for combos processing ..
        // .. we queue all combo actions (instead of spawning out) so they dont get out of sequence
        // note that we're using the same input-af-queue ..
        // .. and its non-ideal as some other event might have snuck in between event and its combo proc
        // .. but a separate queue woudlnt fix it either .. and eitherway shoudlnt be a problem if queue clearance is fast enough
        self.afq_send (Box::new (move || cm.combo_maps_handle_input (bmk, &event)));

        // combo-proc-handled keys should be completely blocked past combo-proc (both keydn and keyup etc)
        // (not least because the actual combo proc is queued for later .. so either we bail early, or we combo-proc and stop cur event)
        EvProp_Stop

    }


    /// Enqueues an action to the input-af-queue with bookkeeping and overflow safeguards.<br>
    /// If the queue backlog hits the emergency threshold, triggers emergency suspend to avoid blocking.
    pub fn afq_send (&self, action: EvCbFn_QueuedProc_T) {
        let cur = self.afq_cur_len.load (Ordering::Relaxed);
        if cur >= AFQ_EMERGENCY_THRESH {
            error! (
                "EMERGENCY: Input-processor AF queue saturated! Backlog: {} >= {} (peak: {}). Suspending Krusty !!",
                cur, AFQ_EMERGENCY_THRESH, self.afq_peak_len.load (Ordering::Relaxed)
            );
            thread::spawn ( || KrustyState::instance().suspend_krusty() );
            return;
        }

        let new_len = self.afq_cur_len.fetch_add (1, Ordering::Relaxed) + 1;
        self.afq_peak_len.fetch_max (new_len, Ordering::Relaxed);

        if let Err(_err) = self.input_af_queue.send (action) {
            self.afq_cur_len.fetch_sub (1, Ordering::Relaxed);
            tracing::warn! ("error trying to send to input-processor af queue !!");
            return;
        }
    }



    /// Formats a compact snapshot of input-af-queue telemetry for diagnostic dumps
    pub fn af_queue_snapshot (&self) -> String {
        let cur = self.afq_cur_len.load (Ordering::Relaxed);
        let peak = self.afq_peak_len.load (Ordering::Relaxed);
        let peak_us = self.afq_peak_exec_us.load (Ordering::Relaxed);
        let peak_fmt = if peak_us < 1000 {
            format! ("{}µs", peak_us)
        } else {
            format! ("{:.1}ms", peak_us as f64 / 1000.0)
        };
        format! ("afq-[len:{}, peak:{}, peak_af:{}]", cur, peak, peak_fmt)
    }


}





/// debug printout
fn _print_kbd_event (wp:&WPARAM, kbs:&KBDLLHOOKSTRUCT) {
    tracing::debug! ("w_param: {:X}, vk_code: {:?}, scanCode: {:#06X}, flags: {:#018b}, time: {}, dwExtraInfo: {:X}",
             wp.0, KbdKey::from(kbs.vkCode as u64), kbs.scanCode, kbs.flags.0, kbs.time, kbs.dwExtraInfo);
}


/// Keyboard lower-level-hook processor
pub unsafe extern "system"
fn kbd_proc (code: c_int, w_param: WPARAM, l_param: LPARAM) -> LRESULT { unsafe {

    let return_call = || { CallNextHookEx (None, code, w_param, l_param) };

    if code < 0 { return return_call() }      // ms-docs says we MUST do this, so ig k fine

    let iproc = InputProcessor::instance();
    /* //.. disabling this, as it's basically never applicable for our usage, and incurs runtime cost on every event
    if iproc.input_bindings.read().unwrap().is_empty() && !CombosMap::instance().is_enabled() {
        iproc.unset_kbd_hook();
        return return_call();
    }*/

    let kb_struct = *(l_param.0 as *const KBDLLHOOKSTRUCT);

    // if we injected this event ourselves, we should just bail
    if kb_struct.dwExtraInfo == KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO { return return_call() }

    //_print_kbd_event (&w_param, &kb_struct);

    use KbdEvent_T::*;
    if let Some(key_ev_t) = match w_param.0 as u32 {
        WM_KEYDOWN      => Some (KbdEvent_KeyDown),
        WM_SYSKEYDOWN   => Some (KbdEvent_SysKeyDown),
        WM_KEYUP        => Some (KbdEvent_KeyUp),
        WM_SYSKEYUP     => Some (KbdEvent_SysKeyUp),
        _               => None,
    } {
        let key = KbdKey::from(u64::from(kb_struct.vkCode));
        let stamp = kb_struct.time;
        let injected = kb_struct.flags & LLKHF_INJECTED == LLKHF_INJECTED;
        let extra_info = kb_struct.dwExtraInfo;

        let ev_src_id = ((key_ev_t as u64) << 32) | (kb_struct.vkCode as u64) | SRC_ID_MASK_KBD;
        let is_repeat = iproc.cache_kbd_event (ev_src_id);
        // ^^ note that currently we're allowing injected events to affect key-repeat flag

        let is_dbl_tap = if key_ev_t == KbdEvent_KeyDown || key_ev_t == KbdEvent_SysKeyDown {
            let is_dbl_tap = iproc.cache_last_press_event (ev_src_id, kb_struct.time);
            !is_repeat && is_dbl_tap
        } else { false };

        let dat = EventDat::key_event { key, key_ev_t, is_repeat, is_dbl_tap, vk_code: kb_struct.vkCode, sc_code: kb_struct.scanCode };

        let event = Event { stamp, injected, extra_info, dat };

        //tracing::debug! ("{:?}", event);

        if iproc.proc_input_event (event) == EvProp_D::EvProp_Stop {
            return LRESULT(1);
            // ^^ returning with non-zero code signals OS to block further processing on the input event
        }
    }

    return_call()
} }





#[allow(non_snake_case)]
fn hi_word (l: u32) -> u16 { ((l >> 16) & 0xffff) as u16 }



static LAST_STAMP: AtomicU32 = AtomicU32::new(0);
#[allow(dead_code)]
fn print_mouse_ev (ev: Event) {
    let last_s = LAST_STAMP.swap(ev.stamp, Ordering::Relaxed);
    let gap_dur = ev.stamp - last_s;
    tracing::debug! ("{ev:?}, {gap_dur:?}");
}


/// mouse lower-level-hook processor
pub unsafe extern "system"
fn mouse_proc (code: c_int, w_param: WPARAM, l_param: LPARAM) -> LRESULT { unsafe {

    let return_call = || { CallNextHookEx (None, code, w_param, l_param) };

    if code < 0 { return return_call() }      // ms-docs says we MUST do this, so ig k fine

    let iproc = InputProcessor::instance();
    /*
    if iproc.input_bindings.read().unwrap().is_empty() {
        iproc.unset_mouse_hook();
        return return_call();
    }*/

    let mh_struct = &*(l_param.0 as *const MSLLHOOKSTRUCT);

    if mh_struct.dwExtraInfo == KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO {
        // if we injected it ourselves, we should just bail (and call the next guy down the line)
        return return_call()
    }

    let stamp = mh_struct.time;
    let injected = mh_struct.flags & LLMHF_INJECTED == LLMHF_INJECTED;
    let extra_info = mh_struct.dwExtraInfo;

    //tracing::debug! ("{:#?}", mh_struct);

    let gen_btn_ev = |btn:MouseButton, btn_ev_t:MouseBtnEv_T| {
        let src_id = ((btn_ev_t as u64) << 32) | u32::from(btn) as u64 | SRC_ID_MASK_MOUSE;
        let is_dbl_tap = if btn_ev_t == BtnDown {
            iproc.cache_last_click_event (src_id, stamp)
        } else { false };
        Some ( btn_event { btn, btn_ev_t, is_dbl_tap, xy: mh_struct.pt.into() } )
    };
    let gen_wheel_ev = |wheel: MouseWheel| {
        let delta = hi_word (mh_struct.mouseData) as i16 as i32;
        let xy = mh_struct.pt.into();
        Some ( wheel_event { wheel, delta, xy } )
    };

    use { MouseButton::*, MouseWheel::*, EventDat::*, MouseBtnEv_T::* };
    if let Some (dat) = match w_param.0 as u32 {
        WM_LBUTTONDOWN => gen_btn_ev ( LeftButton,   BtnDown ),
        WM_RBUTTONDOWN => gen_btn_ev ( RightButton,  BtnDown ),
        WM_MBUTTONDOWN => gen_btn_ev ( MiddleButton, BtnDown ),
        WM_XBUTTONDOWN => {
            match hi_word(mh_struct.mouseData) {
                XBUTTON1 => gen_btn_ev ( X1Button, BtnDown ),
                XBUTTON2 => gen_btn_ev ( X2Button, BtnDown ),
                _ => None,
        } }
        WM_LBUTTONUP => gen_btn_ev ( LeftButton,   BtnUp ),
        WM_RBUTTONUP => gen_btn_ev ( RightButton,  BtnUp ),
        WM_MBUTTONUP => gen_btn_ev ( MiddleButton, BtnUp ),
        WM_XBUTTONUP => {
            match hi_word(mh_struct.mouseData) {
                XBUTTON1 => gen_btn_ev ( X1Button, BtnUp ),
                XBUTTON2 => gen_btn_ev ( X2Button, BtnUp ),
                _ => None,
        } }
        WM_MOUSEWHEEL  => gen_wheel_ev (DefaultWheel   ),
        WM_MOUSEHWHEEL => gen_wheel_ev (HorizontalWheel),

        WM_MOUSEMOVE => Some ( pointer_event { xy: mh_struct.pt.into() } ),
        _ => None,
    } {
        let event = Event { stamp, injected, extra_info, dat };
        //print_mouse_ev(event);

        if iproc.proc_input_event (event) == EvProp_D::EvProp_Stop {
            return LRESULT(1);
            // ^^ returning with non-zero code signals OS to block further processing on the input event
        }
    }

    return_call()
} }






