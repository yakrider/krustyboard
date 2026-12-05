#![allow (dead_code, non_snake_case)]

use std::thread;
use std::time::{Instant, Duration};
use std::sync::{Arc, OnceLock, RwLock};
use std::sync::atomic::{AtomicBool, AtomicU32, Ordering};

use crate::*;
use crate::utils::{Cursors, DimmingOverlay};


// todo : just a reminder that we added some hacky meddling into keycodes and sending key events to get L/R scancodes out on alt/ctrl/shift



pub type Key = KbdKey ;
// ^^ meh, just sugar

pub use utils::{Hwnd, HwndAtomic, Point, PointAtomic};
// ^^ re-exporting these to everyone, as we dont typically import utils::*


#[derive (Debug, Default)]
/// representation for all our atomic flags for states mod-states, modifier-keys, mouse-btn-state etc <br>
/// (Note that this uses Acquire/Release memory ordering semantics, and shouldnt be used as lock/mutex etc)
pub struct Flag (AtomicBool);
// ^^ simple sugar that helps reduce clutter in code

impl Flag {
    /* Note regarding Atomic Memory Ordering usage here ..
       - The Flag struct is intended for use as simple flags, not as synchronization primitives (i.e locks)
       - On x86, there is strong memory model and Acq/Rel is free .. so no benefit to using Relaxed
       - SeqCst however requires a memory fence that could be potentially be costly (flush writes before atomic op etc)
       - For the very rare cases that would require total global ordering with SeqCst, we should just use lib facilities instead!!
    */
    pub fn new (state:bool) -> Flag { Flag (AtomicBool::new(state)) }

    /// toggling returns prior state .. better to use this than to check and set
    pub fn toggle (&self) -> bool { self.0 .fetch_xor (true, Ordering::AcqRel) }

    /// swap stores new state and returns prior state .. better to use this than to update and check/load separately
    pub fn swap   (&self, state:bool) -> bool { self.0 .swap (state, Ordering::AcqRel) }

    pub fn set   (&self) { self.0 .store (true,  Ordering::Release) }
    pub fn clear (&self) { self.0 .store (false, Ordering::Release) }

    pub fn store  (&self, state:bool) { self.0.store (state, Ordering::Release) }

    pub fn is_set   (&self) -> bool {  self.0 .load (Ordering::Acquire) }
    pub fn is_clear (&self) -> bool { !self.0 .load (Ordering::Acquire) }

}




#[derive (Debug)]
pub struct TimeStamp (RwLock<Instant>);

// Note that we have moved everything to using the EventStamp instead so this is just vestigial now

impl TimeStamp {
    pub fn new() -> TimeStamp {
        TimeStamp (RwLock::new (Instant::now()))
    }
    pub fn capture (&self) -> Instant {
        let stamp = Instant::now();
        *self.0.write().unwrap() = stamp;
        stamp
    }
    pub fn get (&self) -> Instant {
        *self.0.read().unwrap()
    }
}



#[derive (Debug, Default)]
pub struct EventStamp (AtomicU32);

impl EventStamp {
    pub fn new() -> EventStamp {
        EventStamp (AtomicU32::default())
    }

    pub fn get  (&self) -> u32 { self.0.load (Ordering::Relaxed) }
    pub fn set  (&self, stamp:u32) { self.0.store (stamp, Ordering::Relaxed) }
    pub fn swap (&self, stamp:u32) -> u32 { self.0.swap (stamp, Ordering::Relaxed) }
}



/// utility sugar to extract the dbl_tap from the right EventDat variant to update flag
pub fn update_dbl_tap (ev:&Event, dbl_flag:&Flag) -> bool {
    let is_dbl_tap = match ev.dat {
        EventDat::btn_event { is_dbl_tap, .. } => is_dbl_tap,
        EventDat::key_event { is_dbl_tap, .. } => is_dbl_tap,
        _ => false
    };
    dbl_flag.store (is_dbl_tap);
    is_dbl_tap
}
/// utility sugar to check if key event is flagged as repeat
pub fn check_rpt_key (ev:&Event) -> bool {
    if let EventDat::key_event { is_repeat, .. } = ev.dat { is_repeat } else { false }
}


/// jiggle the cursor for a short duration as visual reminder of some state change etc
pub fn jiggle_cursor (n:isize, dx:i32, dy:i32, ms:u64) {
    thread::spawn ( move || {
        for _ in 0 .. n {
            MousePointer::move_rel (dx, dy);
            thread::sleep (Duration::from_millis(ms));
            MousePointer::move_rel (-dx, -dy);
        }
    } );
}
/// flash the cursor with a transient color as visual indicator of some state change etc
fn flash_cursor (_n:isize) {
    // re _n .. currently we'll ignore the flash count .. oh well
    let ks = KrustyState::instance();
    let cursors = Cursors::instance();
    // the apply below is spawned, so we wont spawn here
    // .. and it will flash before it switches too
    if !ks.sticky_first_stroke.is_empty() {
        cursors.apply_sfsc()
    } else if !ks.latching_first_stroke.is_empty() {
        cursors.apply_lfsc()
    } else {
        cursors.apply_norm()
    }
}
/// apply transient visual indicator to the cursor (flash cursor if enabled, else jiggle it)
pub fn blip_cursor (n:isize) {
    let cursors = Cursors::instance();
    if cursors.is_enabled() {
        flash_cursor(n)
    } else {
        jiggle_cursor(n,5,5,50)
    }
}




/// KrustyState holds all our direct state flags, or encapsulating state objects like mode-states or modifier-keys collections
// note that we def dont want this clonable (we'd rather clone its Arc than all underlying!)
pub struct KrustyState {
    // having this disallows direct instantiation
    _private: (),

    /// mod_keys obj manage the modifier-keys, their flags, and their action-wrapping
    pub mod_keys: &'static ModKeys,

    /// mode_states obj manage the flagged caps-mode states, their trigger keys etc
    pub mode_states: &'static ModeStates,

    /// mouse obj manages the mouse btns, wheels, wheel-spin invalidations etc
    pub mouse: &'static Mouse,

    /// win-groups obj maanges the qks[1-4] associated window-grouping functionalty
    pub win_groups: &'static WinGroups,

    /// win_snap_dat snapshot holds data to support moving/dragging/resizing windows and window-groups
    pub win_snap_dat : RwLock <WinSnapDat>,

    /// the no_snap is essentially a flag to disable snap, but safer/limited to a hwnd at a time (so no need to cleanup after)
    pub no_snap : HwndAtomic,

    /// the active first-stroke for modkey-sticky two-stroke-combos .. will clear when all modkeys are released
    pub sticky_first_stroke : ComboHashAtomic,

    /// the active first-stroke for latching two-stroke-combos .. will clear only when clear-latches is triggered
    pub latching_first_stroke : ComboHashAtomic,

    /// typically we'd clear any active fsc upon release of modkey or caps, but apps could disable it if they want (e.g. for a qbar fsc)
    pub fsc_clear_on_mk_rel : Flag,

}


// since we'll be passing 'static refs everywhere, we'll just alias it for ease
pub type KR  = &'static Krusty;
pub type KSR = &'static KrustyState;




/// Representation for all full state and data fro our Krusty-Board application
pub struct Krusty {
    // this is mostly just a utility wrapper sugar to pass things around

    // we'll have a _private guard to allow direct instantiation from outside
    _private : (),

    /// KrustyState holds all state flags
    pub ks : &'static KrustyState,

    /// The CombosMap holds all registered combos (key + modifiers + modes) to their mapped actions
    pub cm : &'static CombosMap,

    /// The InputProcessor holds the kbd/mouse bindings, combo-processing-af, the side-thread-queues.<br><br>
    /// This will need to be started separately after setting up all the combos
    pub iproc : &'static InputProcessor,

    /// WinEventsListener runs a listener for window-events like fgnd-win or fgnd-win-title change (to have fngd-win details pre-fetched) <br><br>
    /// This will need to be started separately after setting up all the combos
    pub wel : &'static WinEventsListener,

    /// SysEventsListener runs a listener for system-events like suspend/resume, screen on/off, logon/logoff etc
    /// This too can be started separately after init (if so desired)
    pub sel : &'static SysEventsListener,

    /// Cursors provide functionality to swap cursor-set colors to provide visual feedback
    /// This will need to be separately enabled to be active
    pub cursors : &'static Cursors,

    /// The QuickBar by default provides the ui framework for the quick-bar (but the actual action-grid there should be populated later) <br><br>
    /// This will need to be started separately after setting up all the combos
    pub qbar : &'static QuickBar,

    /// DimmingOverlay maintains a opacity adjustable dark overlay over the entire screen
    pub overlay : &'static DimmingOverlay,
    // ^^ todo .. will have to make this maintain monitor specific overlays instead (ofc w hotplug support etc)

}



/// impl for Krusty-State
impl KrustyState {

    /// Get a 'static ref of the sole instance of the global krusty-state
    pub fn instance () -> &'static KrustyState {
        static INSTANCE: OnceLock <KrustyState> = OnceLock::new();

        INSTANCE .get_or_init ( ||
            KrustyState {
                _private : (),

                mod_keys    : ModKeys::instance(),
                mode_states : ModeStates::instance(),
                mouse       : Mouse::instance(),
                win_groups  : WinGroups::instance(),

                win_snap_dat : RwLock::new (WinSnapDat::default()),
                no_snap      : HwndAtomic::default(),

                sticky_first_stroke   : ComboHashAtomic::default(),
                latching_first_stroke : ComboHashAtomic::default(),
                fsc_clear_on_mk_rel   : Flag::new(true),
            }
        )
    }


    pub fn proc_notice__modkey_down (&'static self, mk:ModKey) {
        if mk == ModKey::caps {
            self.mod_keys.proc_notice__caps_down(self)
        }
        self.mouse.proc_notice__modkey_down (mk,self);
    }
    pub fn proc_notice__modkey_up (&'static self, mk:ModKey) {
        if mk == ModKey::caps {
            self.mod_keys.proc_notice__caps_up(self)
        }
        self.mouse.proc_notice__modkey_up (mk, self);

        // only after the regular updates etc are finished, do we want to check for any fsc actions
        // (this lines up w how combos proc is done after bindings are executed, and ensures flags are updated)
        if !self.mod_keys.some_mk_down() && self.fsc_clear_on_mk_rel.is_set() { self.clear_cur_sticky_fsc() }
    }



    /// this is typically called upon caps-release, but users could manually call this for complex scenarios <br>
    /// (note that user-registered fsc-clearing AFs are bound separately to clearing event for this fsc)
    pub fn clear_sticky_fsc <ICH> (&'static self, fsc:ICH) where ICH : Into<ComboHash> {
        let fsc : ComboHash = fsc.into();
        let sfsc = self.sticky_first_stroke.get();
        if !sfsc.is_empty() && sfsc == fsc {
            //tracing::debug! ("clearing sticky fsc: {:?}", sfsc);
            self.sticky_first_stroke.clear();
            if self.latching_first_stroke.is_empty() {
                Cursors::instance().apply_norm()
            } else {
                Cursors::instance().apply_lfsc()
            }
            // we'll inject an event to trigger user-registered clearing actions .. (which goes to queue)
            Self::inject_fsc_event (sfsc, FscEvent_T::Fsc_Sticky_Cleared);
        }
    }
    pub fn clear_cur_sticky_fsc (&'static self) {
        self.clear_sticky_fsc (self.sticky_first_stroke.get())
    }

    /// this is called upon combo-af of explicit latch-clearing combo, but users could manually call this for complex scenarios <br>
    /// (note that user-registered fsc-clearing AFs are bound separately to clearing event for this fsc)
    pub fn clear_latching_fsc <ICH> (&'static self, fsc:ICH) where ICH : Into<ComboHash> {
        let fsc : ComboHash = fsc.into();
        let last_lfsc = self.latching_first_stroke.get();
        tracing::info! ("Clearing [Latching FSC] : {:?}", last_lfsc);
        if last_lfsc.is_empty() || fsc != last_lfsc {
            blip_cursor(2);
        } else {
            self.latching_first_stroke.clear();
            if self.sticky_first_stroke.is_empty() {
                Cursors::instance().apply_norm()
            } else {
                Cursors::instance().apply_sfsc_w_norm_flash()
            }
            Self::inject_fsc_event (last_lfsc, FscEvent_T::Fsc_Latching_Cleared);
        }
    }
    pub fn clear_cur_latching_fsc (&'static self) {
        self.clear_latching_fsc (self.latching_first_stroke.get())
    }

    pub fn check_cur_sticky_fsc <ICH> (&'static self, fsc:ICH) -> bool where ICH : Into<ComboHash> {
        self.sticky_first_stroke.check_match (fsc.into())
    }


    /// this action is typically auto registered for combos that trigger sticky fscs
    pub fn activate_sticky_fsc <ICH> (&'static self, fsc:ICH) where ICH : Into<ComboHash> {
        // sticky-fscs are typically required to have some mod-key in them and are active until all modkeys are released
        // .. however, we no longer gate them by checking mk-down before activation to accommodate complex user-drive use-cases
        let fsc : ComboHash = fsc.into();
        let last_sfsc = self.sticky_first_stroke.get();
        if fsc != last_sfsc {
            //tracing::debug! ("activating sticky fsc: {:?}", fsc);
            self.fsc_clear_on_mk_rel.store (self.mod_keys.some_mk_down());
            // ^^ if any modkey was active when activating an sfsc, it'll be auto set to clear upon modkey release!
            self.sticky_first_stroke.store(fsc);
            Cursors::instance().apply_sfsc();
            if !last_sfsc.is_empty() {
                // we'll inject (into the queue) the last fsc cleared event so any user registered action can run
                Self::inject_fsc_event (last_sfsc, FscEvent_T::Fsc_Sticky_Cleared);
            }
            Self::inject_fsc_event (fsc, FscEvent_T::Fsc_Sticky_Activated);
        }
    }

    /// this action is typically auto registered for combos that trigger latching fscs
    pub fn activate_latching_fsc <ICH> (&'static self, fsc:ICH) where ICH : Into<ComboHash> {
        let fsc : ComboHash = fsc.into();
        tracing::info! ("Activating [Latching FSC] : {:?}", fsc);
        let last_lfsc = self.latching_first_stroke.get();
        if !last_lfsc.is_empty() {
            Self::inject_fsc_event (last_lfsc, FscEvent_T::Fsc_Latching_Cleared);
        }
        self.latching_first_stroke.store(fsc);
        Self::inject_fsc_event (fsc, FscEvent_T::Fsc_Latching_Activated);

        // we'll provide visual feedback via cursor colors/flashing
        if self.sticky_first_stroke.is_empty() {
            Cursors::instance().apply_lfsc();
        } else {
            Cursors::instance().apply_sfsc_w_lfsc_flash();
        }
    }


    pub fn inject_fsc_event <ICH> (fsc:ICH, fsc_ev:FscEvent_T) where ICH : Into<ComboHash> {
        //tracing::debug! ("injecting [{fsc_ev:?}] for {fsc:?}");
        InputProcessor::instance() .inject_fsc_event ( fsc.into(), fsc_ev );
    }


    /// We'll take the xy point and hwnd for the win-snap dat separately .. the idea is that we might want to
    /// have the snap be taken of hwnd and/or point from in-progress drags even when pointer moves out of hwnd etc
    pub fn capture_win_snap_dat (&'static self, xy:Point, hwnd:Hwnd, wgo:Option<WinGroups_E>) {
        // Note that we also dont want to spawn out the capture, as we often call this right before acting on it
        // (plus metrics show its a couple ms max .. we can live w that)
        *self.win_snap_dat.write().unwrap() = capture_win_snap_dat (self, xy, hwnd, wgo);
    }



    /// Goes through all keys and mouse-btns doing press/rel, and clears out all internal states
    pub fn unstick_all (&'static self) {
        // this is the primary manual escape hatch, so lets capture what was actually stuck before we wipe it
        tracing::warn! ("[UNSTICK_ALL] triggered .. state capture : {}", self.state_snapshot());

        self.mode_states.clear_flags();
        self.mod_keys.unstick_all();
        self.mouse.clear_flags();

        self.sticky_first_stroke.clear();
        self.latching_first_stroke.clear();
        Cursors::instance().apply_norm();

        CapsModKey::clear_caps_lock_state();

        update_tray__krusty_suspend_state (false);    // is_suspended = false

        // the unstick path can be used to recover from odd states .. re-send our status-bar values
        // .. too, since switche may have restarted (and lost them) in the meantime
        crate::utils::sw_status::force_resend();

        let mouse_masked_af = Arc::new ( || {
            use MouseButton::*;

            RightButton.press(); LeftButton.press();
            // ^^ w/o these presses, the esc wont get rid of context menu! .. presumably about where focus is
            RightButton.release(); LeftButton.release(); MiddleButton.release();
            X1Button.release(); X2Button.release();

            // send the Esc to get rid of win context menu
            thread::sleep (Duration::from_millis(50));
            Key::Escape.press_release();

            // now finally, reset hooks
            InputProcessor::instance().re_set_hooks();

            // and setup visual cue
            blip_cursor(3);
        } );
        mouse_action_masked (mouse_masked_af);
        // ^^ this moves pointer to 0xFF,0FF before attempting clicks (is spawned out, ~50ms)
        // .. it wont prevent a context menu from appearing, but at least in typical setups it will be in windows notif area
        // .. which is better than in the random fgnd app .. and afterwards, we can clear the win-notif area context menu w an Esc
        // .. and fgnd focus will be lost, but trying to capture/restore that would be even less worth the trouble

    }



    /// Builds a compact one-line snapshot of all our tracked key/btn/fsc state (for anomaly diagnostics etc)
    pub fn state_snapshot (&'static self) -> String {
        fn b (b:bool) -> char { if b { '¹' } else { '.' } }
        fn f (f:&Flag) -> char { b(f.is_set()) }
        fn k (k:Key) -> char { b(key_is_down_async(k)) }

        let mks = self.mod_keys.ordered_unif_modkeys() .iter() .map (|m| format! (
            "{:?}[d{}a{}m{}c{}db{}os{}]", m.mk,
            f(&m.down), f(&m.active), f(&m.mngd_active), f(&m.consumed), f(&m.dbl_tap), k(m.mk.key())
        ) ) .collect::<Vec<_>>() .join (" ");

        let mss = self.mode_states.ordered_mode_states() .iter() .map (|ms| format! (
            "{:?}[d{}c{}db{}]", ms.ms_t, f(&ms.down), f(&ms.consumed), f(&ms.dbl_tap)
        ) ) .collect::<Vec<_>>() .join (" ");

        let mbs = [ &self.mouse.lbtn, &self.mouse.rbtn, &self.mouse.mbtn, &self.mouse.x1btn, &self.mouse.x2btn ]
            .iter() .map (|bs| format! (
                "{:?}[d{}a{}p{}c{}db{}]", bs.btn, f(&bs.down), f(&bs.active), f(&bs.pending), f(&bs.consumed), f(&bs.dbl_tap)
            ) ) .collect::<Vec<_>>() .join (" ");

        let fgnd = WinEventsListener::instance() .fgnd_info .read() .map (|f| f.exe.clone()) .unwrap_or_default();

        let afq_snap = InputProcessor::instance() .af_queue_snapshot();

        let lgnd = "(dn,actv,mngd,cnsmd,dbl,os,pend)";
        format! (
            //"{lgnd} caps[d{}db{}os{}] | {} | modes: {} | mouse: {} | sfsc:{:?} lfsc:{:?} | rbtn-scroll:{} | fgnd:{} | {}",
            "{lgnd} caps[d{}db{}os{}] | {} | modes: {} | mouse: {} | sfsc:{:?} lfsc:{:?} | fgnd:{} | {}",
            f(&self.mod_keys.caps.down), f(&self.mod_keys.caps.dbl_tap), k(Key::CapsLock),
            mks, mss, mbs, self.sticky_first_stroke.get(), self.latching_first_stroke.get(),
            fgnd, afq_snap,
        )
    }



    pub fn suspend_krusty (&'static self) {
        tracing::warn! ("[SUSPEND_KRUSTY] triggered !!");
        let iproc = InputProcessor::instance();
        if !iproc.are_hooks_set() { return }
        iproc.stop_input_processing();
        update_tray__krusty_suspend_state(true);
        Cursors::instance().apply_sys();
    }
    pub fn un_suspend_krusty (&'static self) {
        tracing::warn! ("[UN_SUSPEND_KRUSTY] triggered !!");
        //InputProcessor::instance().begin_input_processing();
        //update_tray__krusty_suspend_state(false);
        self.unstick_all();
        // ^^ will also update tray-menu suspended state
    }
    pub fn check_krusty_suspended (&'static self) -> bool {
        !InputProcessor::instance().are_hooks_set()
    }

}





/// impl for Krusty data and state struct
impl Krusty {

    /// Get a 'static instance ref of the whole Krusty object (holds the input-processor, krusty-state, the combos-map, quickbar etc)
    pub fn instance() -> &'static Krusty {
        static INSTANCE : OnceLock <Krusty> = OnceLock::new();

        // Note that the ordering of instantiation doesnt matter (no cyclical dependencies) .. but since we've started grabbing
        // .. some instances at init time (mostly for ease, not from necessity), we're noting them below for reference :
        // KrustyState, Cursors, and InputProcessor (iproc) dont grab any of the others (from Krusty) during init
        // CombosMap and Qbar grab KrustyState
        // WinEventsLister grabs an iproc ref (so it can push out fgnd events w/o having to call instance everytime)

        INSTANCE .get_or_init ( ||
            Krusty {
                _private : (),
                ks      : KrustyState::instance(),
                cm      : CombosMap::instance(),
                iproc   : InputProcessor::instance(),
                wel     : WinEventsListener::instance(),
                sel     : SysEventsListener::instance(),
                cursors : Cursors::instance(),
                qbar    : QuickBar::instance(),
                overlay : DimmingOverlay::instance(),
            }
        )
    }

}





/// simple key-action utilities
pub mod key_utils {

    use std::sync::Arc;
    use std::thread;
    use std::time::Duration;
    use crate::*;


    pub fn wrapped_press_release (wrap_key:Key, key_action:fn(Key), key:Key) {
        wrap_key.press(); key_action(key); wrap_key.release();
    }
    pub fn wrapped_action (wrap_key:Key, af:AF) -> AF {
        Arc::new ( move || { wrap_key.press(); af(); wrap_key.release(); } )
    }

    // note that these are ONLY to be used when the mod key states DONT need to be tracked (e.g. in composition fallback actions)
    pub fn ctrl_press_release  (key:Key) { wrapped_press_release (Key::Ctrl,  Key::press_release, key) }
    pub fn shift_press_release (key:Key) { wrapped_press_release (Key::Shift, Key::press_release, key) }
    pub fn alt_press_release   (key:Key) { wrapped_press_release (Key::Alt,   Key::press_release, key) }
    pub fn win_press_release   (key:Key) { wrapped_press_release (Key::LWin,  Key::press_release, key) }

    pub fn double_press_release (key:Key) { key.press_release(); key.press_release(); }


    // we'll define some arc-wrapper util fns, but really, its just as easy to just use arcs directly

    /// wraps a given unitary function closure with NO input args into an Arc Fn
    //pub fn action (f:fn()) -> AF { Arc::new (move || f()) }
    pub fn action<F> (f:F) -> AF
        where F: Fn() + Send + Sync + 'static
    { Arc::new(f) }

    /// wraps a given unitary function closure with ONE input arg into an Arc Fn
    pub fn action_p1 <F,T> (f:F, t:T) -> AF
        where F: Fn(T) +  Send + Sync + 'static,
              T: Copy + Send + Sync + 'static
    { Arc::new ( move || f(t) ) }

    // and for two params
    pub fn action_p2 <F,T,TT> (f:F, t:T, tt:TT) -> AF
        where F: Fn(T,TT) +  Send + Sync + 'static,
              T: Copy + Send + Sync + 'static,
              TT: Copy + Send + Sync + 'static
    { Arc::new ( move || f (t, tt) ) }


    pub fn no_action      (       ) -> AF { Arc::new ( || {} ) }
    pub fn press_action   (key:Key) -> AF { action_p1 (Key::press,           key) }
    pub fn release_action (key:Key) -> AF { action_p1 (Key::release,         key) }
    pub fn base_action    (key:Key) -> AF { action_p1 (Key::press_release,   key) }

    pub fn fast_action    (key:Key) -> AF { action_p1 (double_press_release, key) }
    pub fn ctrl_action    (key:Key) -> AF { action_p1 (ctrl_press_release,   key) }
    pub fn shift_action   (key:Key) -> AF { action_p1 (shift_press_release,  key) }
    pub fn win_action     (key:Key) -> AF { action_p1 (win_press_release,    key) }


    /// wraps a given AF into an action that is spawned in its own thread
    pub fn spawned_action<F> (f:F) -> AF
        where F: Fn() + Send + Sync + 'static
    {
        let af = Arc::new(f);
        Arc::new ( move || {
            let af = af.clone();
            thread::spawn ( move || af() );
    } ) }

    /// wraps a given AF into an action that is spawned in its own thread and executed with the specified milliseconds delay
    pub fn delayed_action<F> (tms:u64, f:F) -> AF
        where F: Fn() + Send + Sync + 'static
    {
        let af = Arc::new(f);
        Arc::new ( move || {
            let af = af.clone();
            thread::spawn ( move || {
                thread::sleep (Duration::from_millis(tms));
                af()
            } );
    } ) }
}


