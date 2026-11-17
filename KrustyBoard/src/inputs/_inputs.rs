
// allow non camel-case names for this entire file
#![allow (non_camel_case_types)]


use std::{
    sync::{LazyLock, Mutex, OnceLock},
    thread::sleep,
    time::Duration,
    mem::size_of,
    os::raw::c_int,
};
use strum_macros::{Display, EnumIter};

use windows::Win32::Foundation::{POINT, RECT};
use windows::Win32::UI::Input::KeyboardAndMouse::*;
use windows::Win32::UI::WindowsAndMessaging::{SetCursorPos, TOUCH_MASK_CONTACTAREA, TOUCH_MASK_ORIENTATION, TOUCH_MASK_PRESSURE, PT_TOUCH};
use windows::Win32::UI::Input::Pointer::{
    InitializeTouchInjection, InjectTouchInput, POINTER_FLAGS, POINTER_TOUCH_INFO, POINTER_FLAG_DOWN,
    POINTER_FLAG_UP, POINTER_FLAG_INCONTACT, POINTER_FLAG_INRANGE, POINTER_FLAG_UPDATE, TOUCH_FEEDBACK_NONE,
};
use rustc_hash::FxHashMap;


use crate::*;


/// Enum representation of all the Keyboard Keys
// we've put actual KbdKey def in kbd_codes just because its such a long enum, but we'll re-export it from here!
pub use super::kbd_codes::KbdKey;

/// representation for hotstrings that can be sent as a sequence of keys
//pub struct KeySequence (pub &'static str);
pub struct KeySequence <'a> (pub &'a str);



/// The keyboard even type is the OS provided down/up or sys-down/up (which fires when Alt is held down etc)
#[allow (non_camel_case_types)]
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub enum KbdEvent_T {
    KbdEvent_KeyDown,
    KbdEvent_SysKeyDown,
    KbdEvent_KeyUp,
    KbdEvent_SysKeyUp,
}

/// Intended as a temp hack to send (possibly extended) scan-codes instead of virtual-key-codes for left/right modifier-keys.
/// .. In particular since machines dont seem to be consistent in what they send, and this ensures the L/R key nature is consistent
static KEY_SWAPS_MAP: LazyLock <FxHashMap <KbdKey,u64>> = LazyLock::new ( || {
    [   (KbdKey::RAlt, 0xE038u64), (KbdKey::RCtrl, 0xE01Du64) , (KbdKey::RShift, 0x0036u64),
        (KbdKey::LAlt, 0x0038u64), (KbdKey::LCtrl, 0x001Du64) , (KbdKey::LShift, 0x002Au64)
    ] .into_iter() .collect::<FxHashMap<KbdKey,u64>>()
} );




/// Representation for left/right/middle and X1/X2 mouse buttons .. others are not fully supported
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone, EnumIter)]
pub enum MouseButton {
    LeftButton,
    MiddleButton,
    RightButton,
    X1Button,
    X2Button,

    #[strum(disabled)]
    OtherButton(u32),
}

/// Representation for the normal (vertical) and horizontal scroll wheels
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone, EnumIter)]
pub enum MouseWheel {
    DefaultWheel,
    HorizontalWheel,

    #[strum(disabled)]
    OtherWheel(u32),
}


/// The mouse-pointer type (with no other property, siimply to differentiate from other mouse-event sources)
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub struct MousePointer;




/// For the mouse-btn, event types can be btn-down, btn-up, or double-click
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub enum MouseBtnEv_T {
    BtnDown,
    BtnUp,
}


/// For the mouse-wheel, event types can be wheel-forwards or wheel-backwards
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub enum MouseWheelEv_T {
    WheelForwards,
    WheelBackwards,
}
impl From<i32> for MouseWheelEv_T {
    fn from (delta: i32) -> Self {
        if delta > 0 { Self::WheelForwards } else { Self::WheelBackwards }
    }
}






/// QbarCellId is a unique id derived from user defined QbarCell enums
/// .. It gets passed into events pumped by qbar, and can be baked into combos for later matching
#[derive (Debug, Default, Eq, PartialEq, Hash, Copy, Clone)]
pub struct QbarCellId (pub u32);
impl QbarCellId {
    /// (0 is reserved as the no-cell / unqualified value)
    pub fn wrapped (v:u32) -> QbarCellId { QbarCellId (v) }
    pub fn is_none (&self) -> bool { self.0 == 0 }
}


/// The quick-bar cell interactions that get injected into the regular input-processing flow as qbar-events
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone, EnumIter)]
pub enum QbarCellEv_T {
    HoverStart, HoverEnd,
    Press, Release, Click,
    RbtnPress, RbtnRelease, RbtnClick,
    MbtnPress, MbtnRelease, MbtnClick,
    WheelFrwd, WheelBkwd,
    HWheelFrwd, HWheelBkwd,
}




#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub enum FscEvent_T {
    Fsc_Sticky_Activated,
    Fsc_Sticky_Cleared,
    Fsc_Latching_Activated,
    Fsc_Latching_Cleared,
}




#[derive (Debug, Display, Eq, PartialEq, Hash, Copy, Clone)]
pub enum SysEvent_T {
    SysEv_Lock,
    SysEv_Unlock,
    SysEv_Logon,
    SysEv_Logoff,
    SysEv_DisplayOn,
    SysEv_DisplayOff,
    SysEv_Suspend,
    SysEv_Resume,
}



/// Input event can be a kbd-key-event, mouse-btn-event, mouse-wheel-event, or mouse-pointer-move (with their associated data)
#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub enum EventDat {
    key_event      { key:KbdKey, key_ev_t:KbdEvent_T, is_repeat:bool, is_dbl_tap:bool, vk_code:u32, sc_code:u32 },
    btn_event      { btn:MouseButton, btn_ev_t:MouseBtnEv_T, is_dbl_tap:bool, xy:Point },
    wheel_event    { wheel:MouseWheel, delta:i32, xy:Point },
    qbar_event     { cell:QbarCellId, qbar_ev_t:QbarCellEv_T },
    fsc_event      { fsc:ComboHash, fsc_ev_t: FscEvent_T },
    fgnd_event     { fgnd_hwnd:Hwnd },
    pointer_event  { xy:Point },
    sys_event      { sys_ev_t:SysEvent_T },

}

#[derive (Debug, Eq, PartialEq, Hash, Copy, Clone)]
pub struct Event {
    pub stamp : u32,
    pub injected : bool,
    pub extra_info : usize,
    pub dat : EventDat,
}





impl KbdKey {

    /// Returns true if a given `KeybdKey` is currently pressed (in the down position).
    pub fn is_pressed (self) -> bool {
        (unsafe { GetAsyncKeyState (u64::from(self) as i32) } >> 0x0F) != 0
    }

    /// Presses a given `KeybdKey`. Note: this means the key will remain in the down position.
    /// One must then call release to create to complete a typical key-down/key-up sequence
    pub fn press (self) { self.send_key_event(false) }

    /// Releases a given `KeybdKey`. This means the key would be in the up position.
    pub fn release (self) { self.send_key_event(true) }

    /// Pesses then Releases a given `KeybdKey`.
    pub fn press_release (self) { self.press(); self.release(); }

    fn send_key_event (self, ev_is_up:bool) {
        // todo : prob build a separate sc-code mechanism so dont have to do hacks like these
        let (code, sc_not_vk) = {
            KEY_SWAPS_MAP .get(&self) .map (|c| (*c, true)) .or (Some((u64::from(self), false)))
                .map (|(c,b)| (c, b || c >= 0xE0)) .unwrap()
        };
        send_keybd_input (code as u16, ev_is_up, sc_not_vk);
    }

    /// Returns true if a keyboard key which supports toggling (ScrollLock, NumLock, CapsLock) is on.
    pub fn is_toggled(self) -> bool {
        unsafe { GetKeyState (u64::from(self) as i32) & 0x0F != 0 }
    }

    /// Returns true if this key is a 'modifier' key (one of left/right/generic versions of [Alt, Ctrl, Shift, Win]
    pub fn is_modifier_key (self) -> bool {
        use KbdKey::*;
        matches! (self, LAlt | RAlt | Alt | LCtrl | RCtrl | Ctrl | LShift | RShift | Shift | LWin | RWin)
    }

}





/// Returns whether the OS async-key-state currently reports this key as down. <br>
/// (Note that for keys we suppress at our hook (e.g caps/ralt) this reflects only what the OS actually got to see)
pub fn key_is_down_async (key:Key) -> bool {
    (unsafe { GetAsyncKeyState (u64::from(key) as i32) } >> 0x0F) != 0
}


/// Sends simulated keyboard events to OS for injection into events-stream
fn send_keybd_input (key_code: u16, up_not_down:bool, sc_not_vk:bool) {

    let keyup_flag = {
        if up_not_down { KEYEVENTF_KEYUP } else { KEYBD_EVENT_FLAGS(0) }
    };
    let ext_key_flag = {
        if sc_not_vk && key_code > 0xFF { KEYEVENTF_EXTENDEDKEY } else { KEYBD_EVENT_FLAGS(0) }
    };
    let (w_vk, w_sc, sc_flag) = {
        if sc_not_vk { (0, key_code, KEYEVENTF_SCANCODE) } else { (key_code, 0, KEYBD_EVENT_FLAGS(0)) }
    };
    let inputs = [ INPUT {
        r#type: INPUT_KEYBOARD,
        Anonymous: INPUT_0 {
            ki: KEYBDINPUT {
                wVk: VIRTUAL_KEY(w_vk),
                wScan: w_sc,
                dwFlags: ext_key_flag | sc_flag | keyup_flag,
                time: 0,
                dwExtraInfo: KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO,
        } }
    } ];

    unsafe { SendInput (&inputs, size_of::<INPUT>() as c_int) };

}





impl KeySequence<'_> {

    pub fn send (&self) {
        self.lag_send(20)
    }
    pub fn lag_send (&self, lag_ms:u64) {
        static UPPER_SYMBOLS: [char; 21] = [
            '!', '@', '#', '$', '%', '^', '&', '*', '(', ')', '_', '+', '{', '}', '|',
            ':', '"', '<', '>', '?', '~',
        ];
        for c in self.0.chars() {
            if let Some(keybd_key) = KbdKey::from_char(c) {
                let uppercase = c.is_uppercase() || UPPER_SYMBOLS.contains(&c);
                if uppercase { KbdKey::LShift.press(); }
                keybd_key.press();
                sleep(Duration::from_millis(lag_ms));
                keybd_key.release();
                if uppercase { KbdKey::LShift.release(); }
            };
    } }

}





impl MouseButton {

    /// Returns true if a given `MouseButton` is currently pressed (in the down position).
    pub fn is_pressed(self) -> bool {
        (unsafe { GetAsyncKeyState (u32::from(self) as i32) } >> 0x0F) != 0
    }

    /// Presses a given `MouseButton`. Note: this will leave the button in the down position.
    /// One must then call release to complete a typical btn-down/btn-up sequence.
    fn _press (self, x:i32, y:i32, abs:bool) {
        use MouseButton::*;
        let (mut ev_flag, data) = match self {
            LeftButton   => (MOUSEEVENTF_LEFTDOWN,    0i32),
            RightButton  => (MOUSEEVENTF_RIGHTDOWN,   0),
            MiddleButton => (MOUSEEVENTF_MIDDLEDOWN,  0),
            X1Button     => (MOUSEEVENTF_XDOWN,       1),
            X2Button     => (MOUSEEVENTF_XDOWN,       2),
            _            => (MOUSE_EVENT_FLAGS(0),    0),
        };
        if abs { ev_flag |= MOUSEEVENTF_ABSOLUTE }
        send_mouse_input (ev_flag, data, x, y)
    }
    pub fn press (self) { self._press (0, 0, false) }
    pub fn press_at (self, x:i32, y:i32) { self._press (x, y, true) }

    /// Releases a given `MouseButton`. This will leave the button in the up position.
    fn _release (self, x:i32, y:i32, abs:bool) {
        use MouseButton::*;
        let (mut ev_flag, data) = match self {
            LeftButton   => (MOUSEEVENTF_LEFTUP,    0i32),
            RightButton  => (MOUSEEVENTF_RIGHTUP,   0),
            MiddleButton => (MOUSEEVENTF_MIDDLEUP,  0),
            X1Button     => (MOUSEEVENTF_XUP,       1),
            X2Button     => (MOUSEEVENTF_XUP,       2),
            _            => (MOUSE_EVENT_FLAGS(0),  0),
        };
        if abs { ev_flag |= MOUSEEVENTF_ABSOLUTE }
        send_mouse_input (ev_flag, data, x, y)
    }
    pub fn release (self) { self._release (0, 0, false) }
    pub fn release_at (self, x:i32, y:i32) { self._release (x, y, true) }

    pub fn press_release (self) { self.press(); self.release(); }

}


impl From<MouseButton> for u32 {

    fn from(button: MouseButton) -> u32 {
        use MouseButton::*;
        match button {
            LeftButton    => 0x01,
            RightButton   => 0x02,
            MiddleButton  => 0x04,
            X1Button      => 0x05,
            X2Button      => 0x06,
            OtherButton(code) => code,
        }
    }

}





impl MouseWheel {

    /// Scrolls the mouse wheel (whether default or horiz wheel) by given delta .. note that typically 120 delta is 1 incr
    pub fn scroll(self, delta: i32) {
        use MouseWheel::*;
        if let Some(flag) = match self {
            DefaultWheel    => Some (MOUSEEVENTF_WHEEL ),
            HorizontalWheel => Some (MOUSEEVENTF_HWHEEL),
            _ => None
        } {
            send_mouse_input(flag, delta, 0, 0);
        }
    }

}





impl MousePointer {

    pub fn pos() -> Point {
        utils::get_pointer_loc()
    }

    /// Moves the mouse relative to its current position by a given amount of pixels.
    pub fn move_rel (dx: i32, dy: i32) {
        let p = Self::pos();
        Self::move_abs (p.x + dx, p.y + dy);
    }

    /// Moves the mouse to a given position based on absolute coordinates. The top left
    /// corner of the screen is (0, 0).
    pub fn move_abs (x: i32, y: i32) {
        unsafe {
            let _ = SetCursorPos (x, y);
        }
    }

}


/// Send simulated mouse events to OS for injection into events-stream
fn send_mouse_input (flags: MOUSE_EVENT_FLAGS, data: i32, dx: i32, dy: i32) {

    let inputs = [ INPUT {
        r#type: INPUT_MOUSE,
        Anonymous: INPUT_0 {
            mi : MOUSEINPUT {
                dx,
                dy,
                mouseData: data as u32,
                dwFlags: flags,
                time: 0,
                dwExtraInfo: KRUSTY_INJECTED_IDENTIFIER_EXTRA_INFO
        } }
    } ];

    unsafe {
        SendInput (&inputs, size_of::<INPUT>() as c_int)
    };

}





// --- touch input pinch-zoom injection ---

/// Injected two-finger pinch-zoom via Win32 touch injection. <br>
/// This is a digitizer/touch path, so it does **not** appear on the LL mouse hook (and will not re-enter combo processing). <br>
/// Apps that consume pinch natively (and the OS conversion to ctrl-wheel) can still see it.
pub struct PinchZoom;

impl PinchZoom {
    /// Complete pinch gesture at the current cursor: contacts down, spread/contract, then up. <br>
    /// Positive `spread_px` zooms in (fingers move apart); negative zooms out.
    pub fn inject (spread_px: i32) {
        let p = MousePointer::pos();
        Self::inject_at (p, spread_px);
    }
    /// Complete pinch gesture centered at `center` (screen pixels).
    pub fn inject_at (center: Point, spread_px: i32) {
        inject_pinch_zoom (center, spread_px);
    }
}


const PINCH_START_RADIUS : i32 = 120;
const PINCH_MIN_RADIUS   : i32 = 4;
const PINCH_CONTACT_PAD  : i32 = 1;

static PINCH_INJECTION_OK : OnceLock <bool> = OnceLock::new();
static PINCH_INJECT_LOCK  : Mutex <()> = Mutex::new (());

fn ensure_touch_injection() -> bool {
    *PINCH_INJECTION_OK .get_or_init ( || {
        unsafe { InitializeTouchInjection (2, TOUCH_FEEDBACK_NONE) } .is_ok()
    } )
}


fn pinch_contact (pointer_id: u32, x: i32, y: i32, flags: POINTER_FLAGS) -> POINTER_TOUCH_INFO {
    let mut c = POINTER_TOUCH_INFO::default();
    let pad = PINCH_CONTACT_PAD;
    c.pointerInfo.pointerType     = PT_TOUCH;
    c.pointerInfo.pointerId       = pointer_id;
    c.pointerInfo.ptPixelLocation = POINT { x, y };
    c.pointerInfo.pointerFlags    = flags;
    c.touchMask    = TOUCH_MASK_CONTACTAREA | TOUCH_MASK_ORIENTATION | TOUCH_MASK_PRESSURE;
    c.rcContact    = RECT { left: x - pad, top: y - pad, right: x + pad, bottom: y + pad };
    c.orientation  = 90;
    c.pressure     = 512;
    c
}

fn pinch_contacts_at (center: Point, radius: i32, phase_flags: POINTER_FLAGS) -> [POINTER_TOUCH_INFO; 2] {
    // we'll impl a diagonal pinch spread direction
    let (dx, dy) = (radius, radius);
    [
        pinch_contact (0, center.x - dx, center.y - dy, phase_flags),
        pinch_contact (1, center.x + dx, center.y + dy, phase_flags),
    ]
}

fn inject_pinch_frame (contacts: &[POINTER_TOUCH_INFO; 2]) {
    let _res = unsafe { InjectTouchInput (contacts) };
    //tracing::info! ("attemping to inject pinch zoom .. info {:?} ..", contacts);
    //tracing::info! ("touch inject result: {:?}", _res);
}

fn inject_pinch_zoom (center: Point, spread_px: i32) {
    tracing::debug! ("injecting pinch zoom, spread {}px at {:?} ..", spread_px, center);
    if !ensure_touch_injection() { return }
    let Ok(_guard) = PINCH_INJECT_LOCK.lock() else { return };
    // ^^ serializes calls so touch/spread/lift ordering stays consistent

    let start_r = PINCH_START_RADIUS;
    let end_r   = (start_r + spread_px) .max (PINCH_MIN_RADIUS);
    let down_flags   = POINTER_FLAG_DOWN   | POINTER_FLAG_INRANGE | POINTER_FLAG_INCONTACT;
    let update_flags = POINTER_FLAG_UPDATE | POINTER_FLAG_INRANGE | POINTER_FLAG_INCONTACT;
    let up_flags     = POINTER_FLAG_UP;

    inject_pinch_frame (&pinch_contacts_at (center, start_r, down_flags));
    inject_pinch_frame (&pinch_contacts_at (center, end_r,   update_flags));
    inject_pinch_frame (&pinch_contacts_at (center, end_r,   up_flags));
}

