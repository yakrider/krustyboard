#![allow (non_snake_case)]

use std::ffi::{c_void, OsString};
use std::mem::{size_of, zeroed};
use std::os::windows::ffi::OsStrExt;
use std::os::windows::prelude::OsStringExt;
use std::path::Path;
use std::sync::{Mutex, RwLock, LazyLock};
use std::sync::atomic::{AtomicIsize, AtomicU64, Ordering};

use windows::core::{HSTRING, PCWSTR, BOOL, PWSTR};
use windows::Win32::Foundation::{POINT, HWND, LPARAM, RECT, WPARAM, HANDLE, CloseHandle, TRUE, FALSE, COLORREF, MAX_PATH};
use windows::Win32::Graphics::Dwm::{DwmGetWindowAttribute, DwmSetWindowAttribute, DWMWA_CLOAKED, DWMWA_EXTENDED_FRAME_BOUNDS, DWMWA_TRANSITIONS_FORCEDISABLED};
use windows::Win32::Graphics::Gdi::{RDW_INTERNALPAINT, RedrawWindow};
use windows::Win32::Security::{GetTokenInformation, TokenElevation, TOKEN_ELEVATION, TOKEN_QUERY};
use windows::Win32::System::Diagnostics::Debug::OutputDebugStringW;
use windows::Win32::UI::Shell::ShellExecuteW;
use windows::Win32::UI::HiDpi::{GetAwarenessFromDpiAwarenessContext, GetDpiAwarenessContextForProcess, GetThreadDpiAwarenessContext, SetThreadDpiAwarenessContext, DPI_AWARENESS, DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2};
use windows::Win32::UI::WindowsAndMessaging::*;
use windows::Win32::System::SystemServices::{APPCOMMAND_MICROPHONE_VOLUME_MUTE, MAX_CLASS_NAME};
use windows::Win32::System::Threading::{OpenProcess, PROCESS_NAME_WIN32, PROCESS_QUERY_LIMITED_INFORMATION, SetPriorityClass, GetCurrentProcess, HIGH_PRIORITY_CLASS, SetThreadPriority, THREAD_PRIORITY_HIGHEST, GetCurrentThread, QueryFullProcessImageNameW, OpenProcessToken};




// Note for the new-types below that they are globaly re-exported from _krusty (and onto crate:*)

// we'll define our own new-type of Hwnd mostly coz HWND doesnt implement Debug, Hash etc
#[derive (Debug, Default, Copy, Clone, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub struct Hwnd (pub(crate) isize);

impl Hwnd {
    pub fn is_valid (&self) -> bool { self.0 != 0 }
}

impl From <HWND> for Hwnd {
    fn from (hwnd:HWND) -> Self { Hwnd(hwnd.0 as _) }
}
impl From <Hwnd> for HWND {
    fn from (hwnd:Hwnd) -> Self { HWND(hwnd.0 as _) }
}
impl From <Hwnd> for isize {
    fn from (hwnd:Hwnd) -> Self { hwnd.0 }
}
impl From <isize> for Hwnd {
    fn from (hwnd: isize) -> Self { Hwnd(hwnd) }
}



// and the atomic version of Hwnd for storage
#[derive (Debug, Default)]
pub struct HwndAtomic (AtomicIsize);

impl HwndAtomic {
    pub fn load (&self) -> Hwnd {
        self.0.load (Ordering::Acquire) .into()
    }
    pub fn store (&self, hwnd:Hwnd) {
        self.0 .store (hwnd.0, Ordering::Release)
    }
    pub fn clear (&self) {
        self.store (Hwnd(0))
    }
    pub fn contains (&self, hwnd:Hwnd) -> bool {
        self.load() == hwnd
    }
    pub fn is_valid (&self) -> bool {
        self.load() != Hwnd(0)
    }
}
impl From <HwndAtomic> for Hwnd {
    fn from (h_at: HwndAtomic) -> Hwnd { h_at.load() }
}
impl From <HwndAtomic> for HWND {
    fn from (h_at: HwndAtomic) -> HWND { h_at.load().into() }
}




// we'll define our own type of Point too, again coz POINT doesnt impl Debug, Hash etc
#[derive (Debug, Default, Copy, Clone, Eq, PartialEq, Ord, PartialOrd, Hash)]
pub struct Point {
    pub x : i32,
    pub y : i32,
}
impl From <POINT> for Point {
    fn from (pt: POINT) -> Point { Point { x: pt.x,  y: pt.y } }
}
impl From <Point> for POINT {
    fn from (pt:Point) -> POINT { POINT { x: pt.x, y: pt.y } }
}



// and the atomic version of Point for storage
#[derive (Debug, Default)]
pub struct PointAtomic (AtomicU64);

impl PointAtomic {
    #[inline] fn pack (x:i32, y:i32) -> u64 {
        ((x as u32 as u64) << 32) | (y as u32 as u64)
    }
    #[inline] fn unpack (xy:u64) -> (i32, i32) {
        ((xy >> 32) as u32 as i32, xy as i32)
    }
    pub fn new (pt:Point) -> PointAtomic {
        PointAtomic ( AtomicU64::new ( Self::pack (pt.x, pt.y) ) )
    }
    pub fn store (&self, pt: Point) {
        self.0.store ( Self::pack (pt.x, pt.y), Ordering::Relaxed );
    }
    pub fn load (&self) -> Point {
        let (x, y) = Self::unpack ( self.0.load (Ordering::Relaxed) );
        Point {x, y}
    }
}
impl From <PointAtomic> for Point {
    fn from (pt_at: PointAtomic) -> Point { pt_at.load() }
}
impl From <PointAtomic> for POINT {
    fn from (pt_at: PointAtomic) -> POINT { pt_at.load().into() }
}




// RAII guard for the win32 handles
struct HandleGuard (HANDLE);
impl Drop for HandleGuard {
    fn drop (&mut self) {
        if !self.0.is_invalid() {
            unsafe { let _ = CloseHandle(self.0); }
        }
    }
}




pub fn win_set_thread_dpi_aware() { unsafe {
    //SetThreadDpiAwarenessContext (DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE);
    SetThreadDpiAwarenessContext (DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2);
} }

pub fn win_set_cur_process_priority_high() -> bool { unsafe {
    SetPriorityClass (GetCurrentProcess(), HIGH_PRIORITY_CLASS) .ok() .is_some()
} }

pub fn win_set_cur_thread_priority_high() -> bool { unsafe {
    SetThreadPriority (GetCurrentThread(), THREAD_PRIORITY_HIGHEST) .ok() .is_some()
} }

pub fn dpi_conv_point (hwnd:Hwnd, p:POINT) -> POINT { unsafe {
    let mut p = POINT { x: p.x, y: p.y };
    let _ = PhysicalToLogicalPoint (hwnd.into(), &mut p);
    p
} }
pub fn get_thread_dpi_awareness() -> DPI_AWARENESS { unsafe {
    GetAwarenessFromDpiAwarenessContext  (GetThreadDpiAwarenessContext())
} }
pub fn get_process_dpi_awareness() -> DPI_AWARENESS { unsafe {
    GetAwarenessFromDpiAwarenessContext (GetDpiAwarenessContextForProcess (GetCurrentProcess()))
} }


pub fn check_window_visible (hwnd:Hwnd) -> bool { unsafe {
    IsWindowVisible (hwnd.into()) .as_bool()
} }

pub fn check_window_cloaked (hwnd:Hwnd) -> bool { unsafe {
    let mut cloaked_state: isize = 0;
    let out_ptr = &mut cloaked_state as *mut isize as *mut c_void;
    let _ = DwmGetWindowAttribute (hwnd.into(), DWMWA_CLOAKED, out_ptr, size_of::<isize>() as u32);
    cloaked_state != 0
} }

pub fn check_window_style (hwnd:Hwnd, style: WINDOW_EX_STYLE) -> bool { unsafe {
    GetWindowLongW (hwnd.into(), GWL_EXSTYLE) & style.0 as i32 != 0
} }
pub fn check_if_app_window (hwnd:Hwnd) -> bool {
    check_window_style (hwnd, WS_EX_APPWINDOW)
}
pub fn check_if_tool_window (hwnd:Hwnd) -> bool {
    check_window_style (hwnd, WS_EX_TOOLWINDOW)
}
pub fn check_if_window_passthrough (hwnd:Hwnd) -> bool {
    check_window_style (hwnd, WS_EX_TRANSPARENT)
}

pub fn check_window_has_owner (hwnd:Hwnd) -> bool { unsafe {
    let hr = GetAncestor (hwnd.into(), GA_ROOTOWNER);
    !hr.is_invalid() && Hwnd::from(hr) != hwnd
} }

pub fn win_check_hwnd (hwnd:Hwnd) -> bool { unsafe {
    IsWindow (Some(hwnd.into())).as_bool()
} }


pub fn win_get_fgnd () -> Hwnd { unsafe {
    GetForegroundWindow().into()
} }
pub fn win_set_fgnd (hwnd:Hwnd) { unsafe {
    let _ = SetForegroundWindow (hwnd.into());
} }

pub fn win_allow_fgnd_all () { unsafe {
    let _ = AllowSetForegroundWindow (ASFW_ANY);
} }

/// Of note, GetWindows only returns z-top, z-next etc of windows of SAME CLASS.
/// So, this cant be used to get regular z-next when querying with topmost hwnd etc
pub fn win_get_class_hwnd__z_next (hwnd:Hwnd) -> Option<Hwnd> { unsafe {
    GetWindow (hwnd.into(), GW_HWNDNEXT) .ok() .map(|h| h.into())
} }
pub fn win_get_class_hwnd__z_first (hwnd:Hwnd) -> Option<Hwnd> { unsafe {
    GetWindow (hwnd.into(), GW_HWNDFIRST) .ok() .map(|h| h.into())
} }

pub fn get_pointer_loc () -> Point { unsafe {
    let mut point = POINT::default();
    let _ = GetCursorPos (&mut point);
    point.into()
} }

pub fn win_get_hwnd_from_point (point:Point) -> Hwnd { unsafe {
    let hwnd = WindowFromPoint (point.into());
    let hwnd = GetAncestor (hwnd, GA_ROOT);
    hwnd.into()
} }
pub fn win_get_hwnd_from_pointer () -> Hwnd {
    win_get_hwnd_from_point (get_pointer_loc())
}

pub fn win_get_window_rect (hwnd:Hwnd) -> RECT { unsafe {
    let mut rect = RECT::default();
    let _ = GetWindowRect (hwnd.into(), &mut rect as *mut RECT);
    rect
} }
pub fn win_get_window_frame (hwnd:Hwnd) -> RECT { unsafe {
    let mut rect = RECT::default();
    let _ = DwmGetWindowAttribute (hwnd.into(), DWMWA_EXTENDED_FRAME_BOUNDS, &mut rect as *mut RECT as *mut c_void, size_of::<RECT>() as u32);
    rect
} }

pub fn win_get_fgnd_rect () -> (Hwnd, RECT) { unsafe {
    let hwnd = GetForegroundWindow();
    let mut rect = RECT::default();
    let _ = GetWindowRect (hwnd, &mut rect as *mut RECT);
    (hwnd.into(), rect)
} }

pub fn win_get_work_area () -> RECT { unsafe {
    let mut rect = RECT::default();
    let _ = SystemParametersInfoW (SPI_GETWORKAREA, 0, Some (&mut rect as *mut RECT as *mut c_void), SYSTEM_PARAMETERS_INFO_UPDATE_FLAGS::default());
    rect
} }


pub fn win_activate (hwnd:Hwnd) { unsafe {
    //tracing::debug!("winapi activate {:?}",hwnd);
    //ShowWindowAsync (hwnd, SW_NORMAL);
    // ^^ this will cause minimized/maximized windows to be restored
    if win_check_minimized (hwnd) {
        let _ = ShowWindowAsync (hwnd.into(), SW_RESTORE);
    } else {
        let _ = ShowWindowAsync (hwnd.into(), SW_SHOW);
    }
    //keybd_event (0, 0, KEYBD_EVENT_FLAGS::default(), 0);
    let _ = SetForegroundWindow (hwnd.into());
} }

pub fn win_send_to_back (hwnd:Hwnd) { unsafe {
    //tracing::debug!("winapi send to back {:?}",(&hwnd));
   let _ = SetWindowPos (hwnd.into(), Some(HWND_BOTTOM), 0, 0, 0, 0, SWP_NOMOVE|SWP_NOSIZE|SWP_NOACTIVATE);
} }
pub fn win_hide (hwnd:Hwnd) { unsafe {
    //tracing::debug!("winapi hide {:?}",hwnd);
    let _ = ShowWindow (hwnd.into(), SW_HIDE);
} }
pub fn win_show (hwnd:Hwnd) { unsafe {
    //tracing::debug!("winapi show {:?}",hwnd);
    let _ = ShowWindow (hwnd.into(), SW_SHOW);
} }
pub fn win_show_no_activate (hwnd:Hwnd) { unsafe {
    //tracing::debug!("winapi show no-act {:?}",hwnd);
    let _ = ShowWindow (hwnd.into(), SW_SHOWNOACTIVATE);
} }
pub fn win_close (hwnd:Hwnd) { unsafe {
    //tracing::debug!("winapi close {:?}",hwnd);
    //CloseWindow(hwnd);
    // note ^^ that the u32 'CloseWindow' cmd actually minimizes it, to close, send it a WM_CLOSE msg
    let _ = PostMessageA (Some(hwnd.into()), WM_CLOSE, WPARAM::default(), LPARAM::default());
} }
pub fn win_check_minimized (hwnd:Hwnd) -> bool { unsafe {
    IsIconic (hwnd.into()).as_bool()
} }
pub fn win_minimize (hwnd:Hwnd) { unsafe {
    let _ = ShowWindowAsync (hwnd.into(), SW_MINIMIZE);
} }
pub fn win_set_anim_disabled (hwnd:Hwnd, disabled:bool) { unsafe {
    let disabled : BOOL = if disabled { TRUE } else { FALSE };
    let _ = DwmSetWindowAttribute (hwnd.into(), DWMWA_TRANSITIONS_FORCEDISABLED, &disabled as *const BOOL as *const _, size_of::<BOOL>() as _);
} }
pub fn win_set_full_transparent (hwnd:Hwnd) { unsafe {
    let _ = SetLayeredWindowAttributes (hwnd.into(), COLORREF::default(), 0, LWA_ALPHA);
} }
pub fn win_get_placement (hwnd:Hwnd) -> WINDOWPLACEMENT { unsafe {
    let mut win_state =  WINDOWPLACEMENT::default();
    let _ = GetWindowPlacement (hwnd.into(), &mut win_state);
    win_state
} }
pub fn win_set_placement (hwnd:Hwnd, wp:&mut WINDOWPLACEMENT) { unsafe {
    let _ = SetWindowPlacement (hwnd.into(), &*wp);
} }
pub fn win_check_maximized (hwnd:Hwnd) -> bool {
    (win_get_placement(hwnd).showCmd as i32) == SW_SHOWMAXIMIZED.0
}
pub fn win_maximize (hwnd:Hwnd) { unsafe {
    let _ = ShowWindowAsync (hwnd.into(), SW_MAXIMIZE);
} }
pub fn win_restore (hwnd:Hwnd) { unsafe {
    let _ = ShowWindowAsync (hwnd.into(), SW_RESTORE);
} }
pub fn win_toggle_maximize (hwnd:Hwnd) { unsafe {
    let mut win_state =  WINDOWPLACEMENT::default();
    let _ = GetWindowPlacement (hwnd.into(), &mut win_state);
    if (win_state.showCmd as i32) == SW_SHOWMAXIMIZED.0 || (win_state.showCmd as i32) == SW_SHOWMINIMIZED.0 {
        let _ = ShowWindowAsync (hwnd.into(), SW_RESTORE);
    } else {
        let _ = ShowWindowAsync (hwnd.into(), SW_SHOWMAXIMIZED);
    }

} }

pub fn win_redraw (hwnd:Hwnd) { unsafe {
    let _ = RedrawWindow ( Some(hwnd.into()), None, None, RDW_INTERNALPAINT );
} }


pub fn set_cursor (cursor_style:PCWSTR) { unsafe {
    SetCursor (LoadCursorW (None, cursor_style) .ok());
} }


// re the win move options below .. the sync MoveWindow can end up hogging cpu for no reason, and the async use should be mostly unnoticeable
pub fn win_move_to (hwnd:Hwnd, x:i32, y:i32, width:i32, height:i32) {
    win_move_to_async (hwnd, x, y, width, height);
}
pub fn win_move_to_sync (hwnd:Hwnd, x:i32, y:i32, width:i32, height:i32) { unsafe {
    let _ = MoveWindow (hwnd.into(), x, y, width, height, false);
    // ^^ the bool param at end flags whether to repaint or not .. and setting that true eats up cpu for little benefit
} }
pub fn win_move_to_async (hwnd:Hwnd, x:i32, y:i32, width:i32, height:i32) { unsafe {
    let _ = SetWindowPos ( hwnd.into(), None, x, y, width, height, SWP_NOACTIVATE | SWP_NOZORDER | SWP_ASYNCWINDOWPOS );
} }
pub fn win_fgnd_move_rel (dx:i32, dy:i32) {
    let (hwnd, r) = win_get_fgnd_rect();
    win_move_to_async (hwnd.into(), r.left + dx, r.top + dy, r.right-r.left, r.bottom-r.top);
}


pub fn win_find_by_win_class (cls:&str) -> Option<Hwnd> { unsafe {
   FindWindowW (&HSTRING::from(cls), PCWSTR::null()) .ok() .map (|h| h.into())
} }



pub fn win_fgnd_stretch (dx:i32, dy:i32) { unsafe {
    let (hwnd, r) = win_get_fgnd_rect();
    let _ = MoveWindow (hwnd.into(), r.left, r.top, r.right-r.left+dx, r.bottom-r.top+dy, true);
} }


pub fn win_fgnd_center () { unsafe {
    let scr_w = GetSystemMetrics(SM_CXSCREEN);
    let (hwnd, r) = win_get_fgnd_rect();
    let _ = MoveWindow (hwnd.into(), (scr_w - (r.right - r.left))/2, r.top, r.right-r.left, r.bottom-r.top, true);
} }


/// centers if past beyond screen bounds, uses full screen area (incl taskbar etc)
pub fn win_fgnd_center_if_past_screen () { unsafe {
    let scr_w = GetSystemMetrics(SM_CXSCREEN);
    let (hwnd, r) = win_get_fgnd_rect();
    if r.right > (scr_w - 30) {
        let (w, h) = (r.right - r.left,  r.bottom - r.top);
        let _ = MoveWindow (hwnd.into(), (scr_w - w)/2 + 100, r.top, w, h, true);
    }
} }
/// places screen to right of workarea (uses usable screen area, not incl taskbar etc)
pub fn win_fgnd_place_right_if_past_screen () { unsafe {
    let wa = win_get_work_area();
    let (hwnd, r) = win_get_fgnd_rect();
    if r.right > wa.right || r.bottom > wa.bottom || r.top < wa.top || r.left < wa.left {
        let (w, h) = (r.right - r.left,  r.bottom - r.top);
        let _ = MoveWindow (hwnd.into(), wa.right - w, r.top, w, h, true);
    }
} }


pub fn win_check_if_topmost (hwnd: Hwnd) -> bool { unsafe {
    GetWindowLongW (hwnd.into(), GWL_EXSTYLE) as u32 & WS_EX_TOPMOST.0 == WS_EX_TOPMOST.0
} }

fn win_change_always_on_top (hwnd: Hwnd, z_val:HWND) { unsafe {
    let _ = SetWindowPos (hwnd.into(), Some(z_val), 0, 0, 0, 0, SWP_NOMOVE|SWP_NOSIZE|SWP_NOACTIVATE);
} }
pub fn win_set_always_on_top   (hwnd: Hwnd) { win_change_always_on_top (hwnd, HWND_TOPMOST) }
pub fn win_unset_always_on_top (hwnd: Hwnd) { win_change_always_on_top (hwnd, HWND_NOTOPMOST) }

fn win_fgnd_change_always_on_top (z_val:HWND) { unsafe {
    win_change_always_on_top (GetForegroundWindow().into(), z_val);
} }
pub fn win_fgnd_set_always_on_top ()   { win_change_always_on_top (win_get_fgnd(), HWND_TOPMOST) }
pub fn win_fgnd_unset_always_on_top () { win_change_always_on_top (win_get_fgnd(), HWND_NOTOPMOST) }

pub fn win_fgnd_toggle_always_on_top () { unsafe {
    let is_topmost = GetWindowLongW (GetForegroundWindow(), GWL_EXSTYLE) as u32 & WS_EX_TOPMOST.0 == WS_EX_TOPMOST.0;
    let z_tog_val = if is_topmost { HWND_NOTOPMOST } else { HWND_TOPMOST };
    win_fgnd_change_always_on_top (z_tog_val)
} }

pub fn win_fgnd_toggle_titlebar () { unsafe {
    // works but only for win32 apps, not for UWP etc
    let hwnd = GetForegroundWindow();
    let style = GetWindowLongW (hwnd, GWL_STYLE);
    //println! ( "{:#x?}", ( style, style as u32, (WS_CAPTION | WS_SYSMENU).0, style as u32 & (!(WS_CAPTION | WS_SYSMENU)).0 ) );
    //println! ( "{:#x?}", ( style as u32 & !((WS_CAPTION | WS_SYSMENU).0), style as u32 | (WS_CAPTION | WS_SYSMENU).0) );
    if style as u32 & WS_CAPTION.0 > 0 {
        SetWindowLongW (hwnd, GWL_STYLE, (style as u32 & (!(WS_CAPTION | WS_SYSMENU)).0) as i32);
    } else {
        SetWindowLongW (hwnd, GWL_STYLE, (style as u32 | (WS_CAPTION | WS_SYSMENU).0) as i32 );
    }
} }


pub fn win_fgnd_toggle_vertmax () { unsafe {
    // works by sending doubleclick at top of window (which also works manually)
    let _ = PostMessageW (Some(GetForegroundWindow()), WM_NCLBUTTONDBLCLK, WPARAM(HTTOP as _), LPARAM(0));
} }


pub fn win_fgnd_toggle_max () {
    win_toggle_maximize (win_get_fgnd())
}

pub fn _win_get_screen_metrics () -> (i32, i32) { unsafe {
    (GetSystemMetrics(SM_CXSCREEN), GetSystemMetrics(SM_CYSCREEN))
} }

pub fn win_fgnd_min () { unsafe {
    let hwnd = GetForegroundWindow();
    //PostMessageW (hwnd, WM_SYSCOMMAND, WPARAM(SC_MINIMIZE as _), LPARAM(0));
    //ShowWindowAsync (hwnd, SW_MINIMIZE);
    win_minimize (Hwnd(hwnd.0 as _));
} }
pub fn win_fgnd_min_and_back () {
    win_min_and_back (win_get_fgnd())
}
pub fn win_min_and_back (hwnd:Hwnd) {
    //PostMessageW (hwnd, WM_SYSCOMMAND, WPARAM(SC_MINIMIZE as _), LPARAM(0));
    win_minimize (hwnd);
    win_send_to_back (hwnd);
}



pub fn get_fgnd_win_title () -> String { unsafe {
    get_win_title (GetForegroundWindow().into())
} }
pub fn get_win_title (hwnd:Hwnd) -> String { unsafe {
    const MAX_LEN : usize = 512;
    let mut lpstr : [u16; MAX_LEN] = [0; MAX_LEN];
    let copied_len = GetWindowTextW (hwnd.into(), &mut lpstr);
    String::from_utf16_lossy (&lpstr[..(copied_len as _)])
} }


pub fn get_fgnd_win_class () -> String { unsafe {
    get_win_class_by_hwnd (GetForegroundWindow().into())
} }
pub fn get_win_class_by_hwnd (hwnd:Hwnd) -> String { unsafe {
    let mut lpstr: [u16; MAX_CLASS_NAME.0 as usize] = zeroed();
    let len = GetClassNameW (hwnd.into(), &mut lpstr);
    String::from_utf16_lossy(&lpstr[..(len as _)])
} }


pub fn get_fgnd_win_exe () -> Option<String> {
    get_exe_by_hwnd ( win_get_fgnd() )
}
pub fn get_exe_by_hwnd (hwnd:Hwnd) -> Option<String> {
    get_exe_by_pid ( get_pid_by_hwnd (hwnd))
}
pub fn get_exe_by_pid (pid:u32) -> Option<String> { unsafe {
    let h_proc = OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION, false, pid) .ok() ?;
    let _ph_guard = HandleGuard (h_proc);
    let mut buf: [u16; MAX_PATH as usize] = zeroed();
    let mut buf_len = buf.len() as u32;
    QueryFullProcessImageNameW ( h_proc, PROCESS_NAME_WIN32, PWSTR(buf.as_mut_ptr()), &mut buf_len) .ok()?;
    OsString::from_wide (&buf[..buf_len as usize]) .to_string_lossy() .rsplit ("\\") .next() .map (|s| s.to_string())
} }

pub fn get_pid_by_hwnd (hwnd:Hwnd) -> u32 { unsafe {
    let mut pid = 0u32;
    let _ = GetWindowThreadProcessId (hwnd.into(), Some(&mut pid));
    pid
} }


pub fn check_cur_proc_elevated () -> Option<bool> {
    check_proc_elevated ( unsafe { GetCurrentProcess() } )
}
pub fn check_hwnd_elevated (hwnd: Hwnd) -> Option<bool> { unsafe {
    let mut pid : u32 = 0;
    let _thread_id = GetWindowThreadProcessId (hwnd.into(), Some(&mut pid));
    if pid == 0 { return None }
    let h_proc = OpenProcess (PROCESS_QUERY_LIMITED_INFORMATION, false, pid) .ok()?;
    let _ph_guard = HandleGuard (h_proc);
    check_proc_elevated (h_proc)
} }
pub fn check_proc_elevated (h_proc:HANDLE) -> Option<bool> { unsafe {
    let mut h_token = HANDLE::default();
    OpenProcessToken (h_proc, TOKEN_QUERY, &mut h_token) .ok()?;
    let _token_guard = HandleGuard (h_token);
    let mut token_info : TOKEN_ELEVATION = TOKEN_ELEVATION::default();
    let mut token_info_len = size_of::<TOKEN_ELEVATION>() as u32;
    GetTokenInformation (
        h_token, TokenElevation, Some(&mut token_info as *mut _ as *mut _),
        token_info_len, &mut token_info_len
    ) .ok()?;
    Some (token_info.TokenIsElevated != 0)
} }



pub fn write_win_dbg_string (msg:&str) { unsafe {
    let msg_wide : Vec<u16> = msg.encode_utf16().chain(std::iter::once(0)).collect();
    OutputDebugStringW (PCWSTR(msg_wide.as_ptr()));
} }


/// Opens a file, folder or url with its default (shell-associated) application
/// .. on failure, returns the shell-execute error code (which is always <= 32)
pub fn shell_open_path (path:&Path) -> Result <(), i32> { unsafe {
    let path_wide : Vec <u16> = path.as_os_str() .encode_wide() .chain (std::iter::once(0)) .collect();
    let h_inst = ShellExecuteW (
        None, PCWSTR::null(), PCWSTR(path_wide.as_ptr()), PCWSTR::null(), PCWSTR::null(), SW_SHOWNORMAL
    );
    // note: shell-execute returns a value > 32 on success .. (values <= 32 are error codes)
    match h_inst.0 as usize {
        v if v > 32 => Ok (()),
        v           => Err (v as i32),
    }
} }


pub fn mic_mute_toggle () { unsafe {
    // note that the 'mute' appcommands actually do toggle, both for mic and volume
    let _ = PostMessageW (
        Some (GetForegroundWindow()),
        WM_APPCOMMAND,
        WPARAM (0),
        LPARAM ((APPCOMMAND_MICROPHONE_VOLUME_MUTE.0 << 16) as _)
    );
} }








// we'll use a static rwlocked vec to store enum-windows from callbacks, and a mutex to ensure only one enum-windows call is active
#[allow(non_upper_case_globals)]
static enum_hwnds_lock : LazyLock <Mutex <()>> = LazyLock::new (|| Mutex::new(()));
#[allow(non_upper_case_globals)]
static enum_hwnds : LazyLock <RwLock <Vec <Hwnd>>> = LazyLock::new (|| RwLock::new (vec!()));



type WinEnumCb = unsafe extern "system" fn (HWND, LPARAM) -> BOOL;

fn win_get_hwnds_w_filt (filt_fn: WinEnumCb) -> Vec<Hwnd> { unsafe {
    let lock = enum_hwnds_lock.lock().unwrap();
    *enum_hwnds.write().unwrap() = Vec::with_capacity(50);   // setting up some excess capacity to reduce reallocations
    let _ = EnumWindows ( Some(filt_fn), LPARAM::default() );
    let hwnds = enum_hwnds.write().unwrap().drain(..).collect();
    drop(lock);
    hwnds
} }
pub fn win_get_switcher_hwnd__z_first () -> Option<Hwnd> {
    win_get_switcher_filt_hwnds().first().copied()
}
pub fn win_get_switcher_hwnd__z_second () -> Option<Hwnd> {
    win_get_switcher_filt_hwnds() .iter().filter (|&h| !win_check_minimized(*h)) .skip(1) .next() .copied()
}
pub fn win_get_switcher_hwnd__top_two () -> Vec<Hwnd> {
    let mut hwnds = win_get_switcher_filt_hwnds();
    hwnds.truncate(2);
    hwnds
}

pub fn win_get_switcher_filt_hwnds () -> Vec<Hwnd> {
    win_get_hwnds_w_filt (win_enum_cb_switcher_filt)
}
pub unsafe extern "system" fn win_enum_cb_switcher_filt (hwnd:HWND, _:LPARAM) -> BOOL {
    let retval = BOOL (true as i32);
    if !check_window_visible   (hwnd.into())  { return retval }
    if  check_window_cloaked   (hwnd.into())  { return retval }
    if !check_if_app_window (hwnd.into()) {
        if  check_window_has_owner (hwnd.into())  { return retval }
        if  check_if_tool_window   (hwnd.into())  { return retval }
    }
    enum_hwnds.write().unwrap() .push (hwnd.into());
    retval
}

pub fn win_get_ide_dialog_hwnds() -> Vec<Hwnd> {
    win_get_hwnds_w_filt (win_enum_cb_ide_dialog_filt)
}
pub unsafe extern "system" fn win_enum_cb_ide_dialog_filt (hwnd:HWND, _:LPARAM) -> BOOL {
    let retval = BOOL (true as i32);
    //if !check_window_visible (hwnd.into())  { return retval }
    if  check_window_cloaked (hwnd.into())  { return retval }
    if  check_if_tool_window (hwnd.into())  { return retval }
    //if  check_window_has_owner (hwnd.into())  { return retval }
    if get_win_class_by_hwnd (hwnd.into()) != "SunAwtDialog" { return retval }
    if get_exe_by_hwnd (hwnd.into()) .filter (|s| crate::utils::IDE_EXES.contains(s)) .is_none() { return retval }
    enum_hwnds.write().unwrap() .push (hwnd.into());
    retval
}















#[cfg(test)] #[test]
pub fn test_mic_mute_toggle () {
    // todo: gotta cleanup these quick test portions
    use windows::Win32::System::SystemServices::{APPCOMMAND_VOLUME_MUTE};
    crate::utils::open_mic_cpl();
    //mic_mute_toggle();
    //let _ = std::process::Command::new("rundll32.exe").arg("user32.dll,MessageBeep").spawn();
    let _ = std::process::Command::new("rundll32.exe").arg("shell32.dll,Control_RunDLL").arg("mmsys.cpl,,1").spawn();
    unsafe{PostMessageW (Some(GetForegroundWindow()), WM_APPCOMMAND, WPARAM(0), LPARAM((APPCOMMAND_VOLUME_MUTE.0 << 16) as _));}
    std::thread::sleep(std::time::Duration::from_millis(500));
    unsafe{PostMessageW (Some(GetForegroundWindow()), WM_APPCOMMAND, WPARAM(0), LPARAM((APPCOMMAND_VOLUME_MUTE.0 << 16) as _));}
    std::thread::sleep(std::time::Duration::from_millis(100));
    //unsafe{PostMessageW (GetForegroundWindow(), WM_APPCOMMAND, WPARAM(0), LPARAM((APPCOMMAND_MEDIA_PLAY_PAUSE.0 << 16) as _));}
    //std::thread::sleep(std::time::Duration::from_millis(100));

    // quick fn hooked to main in examples/test to quickly rerun testing here
    println! ("todo..");
    //println!("{:?}",get_fgnd_win_class());

    //super::brightness::incr_brightness(1);
    //enum_windows_test();

}
