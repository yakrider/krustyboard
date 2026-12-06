#![allow (non_camel_case_types)]

use std::{thread, time::Duration};
use std::mem::size_of;
use std::ffi::OsStr;
use std::os::windows::ffi::OsStrExt;
use std::sync::{Condvar, Mutex, OnceLock};
use windows::core::PCWSTR;
use windows::Win32::Foundation::ERROR_SUCCESS;
use windows::Win32::System::Registry::{
    HKEY_CURRENT_USER, RegGetValueW, REG_ROUTINE_FLAGS,
    RRF_RT_REG_DWORD, RRF_RT_REG_EXPAND_SZ, RRF_RT_REG_SZ,
};
use windows::Win32::UI::HiDpi::GetDpiForSystem;
use windows::Win32::Graphics::Gdi::{
    BITMAP, HBITMAP, HGDIOBJ, CreateBitmap, DeleteObject, GetBitmapBits, GetObjectW, SetBitmapBits,
};
use windows::Win32::System::LibraryLoader::{GetModuleHandleW, GetProcAddress};
use windows::Win32::UI::WindowsAndMessaging as wm;
use windows::Win32::UI::WindowsAndMessaging::{
    HCURSOR, HICON, ICONINFO, SYSTEM_CURSOR_ID, SYSTEM_PARAMETERS_INFO_ACTION,
    SPI_SETCURSORS, SPIF_SENDCHANGE, IMAGE_CURSOR,
    LR_LOADFROMFILE, LR_SHARED, LR_DEFAULTSIZE, LR_COPYFROMRESOURCE,
    LoadImageW, GetIconInfo, CopyIcon, CopyImage, SetSystemCursor,
    CreateIconIndirect, SystemParametersInfoW,
};
use crate::utils;
use crate::Flag;




// Undocumented action used by Windows Settings -> Accessibility to apply
// CursorBaseSize immediately. pvParam is the size *value* (not a pointer).
// GETCURSORSIZE -> 0x2028, SETCURSORSIZE -> 0x2029)
const SPI_SETCURSORSIZE : SYSTEM_PARAMETERS_INFO_ACTION = SYSTEM_PARAMETERS_INFO_ACTION(0x2029);

// SetThreadCursorCreationScaling special values:
// CURSOR_CREATION_SCALING_NONE = 1, CURSOR_CREATION_SCALING_DEFAULT = 2
// not the user's accessibility size (that's CursorBaseSize, cached separately).
const CURSOR_CREATION_SCALING_DEFAULT : u32 = 2;



#[derive (Debug, Copy, Clone)]
enum CursorSrc {
    // Bitmaps built once at init and kept for the life of the app.
    // CreateIconIndirect copies them and tags w dpi flag (unlike CopyIcon)
    Bitmaps { color: isize, mask: isize, x: u32, y: u32 },
    // Fallback for icons with no parseable .cur frame (e.g. .ani)
    Icon (isize),
}


#[derive (Debug, Copy, Clone)]
pub struct Cursor {
    src    : CursorSrc,
    sys_id : SYSTEM_CURSOR_ID,
}
impl Cursor {
    fn apply (&self) { unsafe {
        if self.sys_id.0 == 0 { return }
        // SetSystemCursor consumes the handle it's given, hence a fresh creation
        let icon = match self.src {
            CursorSrc::Bitmaps { color, mask, x, y } => CreateIconIndirect (&ICONINFO {
                fIcon: false.into(), xHotspot: x, yHotspot: y,
                hbmMask:  HBITMAP(mask as _), hbmColor: HBITMAP(color as _),
            }),
            CursorSrc::Icon (hicon) => CopyIcon (HICON (hicon as _)),
        };
        if let Ok (icon) = icon {
            let _ = SetSystemCursor (HCURSOR (icon.0), self.sys_id);
        }
    } }
}





// specs for each sys defined cursor, incl ids, lookup path in registroy, and whether to swp them
// Note that while there are only these 13 system-cursors defined ..
// .. there are IDC_<?> constants for a bunch of other cursors which apps can load and use ..
// .. so anything like that wont be globally swappable like here .. (e.g right-arrow, up-arrrow, idc-pin etc)
struct CurSpec { idc: PCWSTR, ocr: SYSTEM_CURSOR_ID, reg_name: &'static str, swap: bool }

const CUR_SPECS: [CurSpec; 13] = [
    CurSpec { idc: wm::IDC_NO,          ocr: wm::OCR_NO,          reg_name: "No",          swap: true  },
    CurSpec { idc: wm::IDC_ARROW,       ocr: wm::OCR_NORMAL,      reg_name: "Arrow",       swap: true  },
    CurSpec { idc: wm::IDC_HAND,        ocr: wm::OCR_HAND,        reg_name: "Hand",        swap: true  },
    CurSpec { idc: wm::IDC_WAIT,        ocr: wm::OCR_WAIT,        reg_name: "Wait",        swap: true  },
    CurSpec { idc: wm::IDC_IBEAM,       ocr: wm::OCR_IBEAM,       reg_name: "IBeam",       swap: true  },
    CurSpec { idc: wm::IDC_SIZENS,      ocr: wm::OCR_SIZENS,      reg_name: "SizeNS",      swap: true  },
    CurSpec { idc: wm::IDC_SIZEWE,      ocr: wm::OCR_SIZEWE,      reg_name: "SizeWE",      swap: true  },
    CurSpec { idc: wm::IDC_SIZENWSE,    ocr: wm::OCR_SIZENWSE,    reg_name: "SizeNWSE",    swap: true  },
    CurSpec { idc: wm::IDC_SIZENESW,    ocr: wm::OCR_SIZENESW,    reg_name: "SizeNESW",    swap: true  },
    CurSpec { idc: wm::IDC_SIZEALL,     ocr: wm::OCR_SIZEALL,     reg_name: "SizeAll",     swap: true  },
    CurSpec { idc: wm::IDC_HELP,        ocr: wm::OCR_HELP,        reg_name: "Help",        swap: false },
    CurSpec { idc: wm::IDC_CROSS,       ocr: wm::OCR_CROSS,       reg_name: "Crosshair",   swap: false },
    CurSpec { idc: wm::IDC_APPSTARTING, ocr: wm::OCR_APPSTARTING, reg_name: "Appstarting", swap: false },
];






#[derive (Debug, Copy, Clone)]
pub struct CursorSet ([Cursor; 13]);

impl CursorSet {
    fn apply (&self) {
        for (cursor, spec) in self.0.iter().zip (CUR_SPECS) {
            if spec.swap { cursor.apply() }
        }
    }
}




#[derive (Debug, Default, Copy, Clone, Eq, PartialEq)]
struct RGB { r:u8, g:u8, b:u8 }

const NORM_COLOR  : RGB = RGB { r: 0xC0, g: 0xE0, b: 0x00 };  // yellow-greenish
const SFSC_COLOR  : RGB = RGB { r: 0x00, g: 0xE0, b: 0xFF };  // blueish
const LFSC_COLOR  : RGB = RGB { r: 0xFF, g: 0x50, b: 0xFF };  // pinkish
const FLASH_COLOR : RGB = RGB { r: 0xF0, g: 0xF0, b: 0xF0 };  // white



// Index order matters: sets are indexed by `CursorStyle as usize`.
#[derive (Copy, Clone)]
enum CursorStyle { System, Normal, Sticky, Latching, Flash }
use CursorStyle::*;



#[derive (Copy, Clone)]
struct CursorRequest { target: CursorStyle, flash: Option <CursorStyle> }




pub struct Cursors {
    enabled : Flag,           // we'll only swap cursors if explicitly enabled
    sets  : [CursorSet; 5],   // backup of system cursors + one per triad color, indexed by CursorStyle
    req   : Mutex <Option <CursorRequest>>,
    waker : Condvar,
}

impl Cursors {

    // once this is inited, it can serve as immutable backup of original system cursors
    pub fn instance() -> &'static Cursors {
        static INSTANCE : OnceLock <&'static Cursors> = OnceLock::new();

        *INSTANCE .get_or_init ( || {

            // and reset system cursors in case we were restarted from some prior switched cursors (by ourselves or others)
            Cursors::reset_system_cursors();

            // before we start grabbing system cursors, we want to ensure our thread is dpi-aware so we get the scaled bitmaps
            utils::win_set_thread_dpi_aware();

            // and specifically, we need to inform windows what dpi scales we'll be creating cursors for such that it will tag
            // those cursors appropriately and windows can render them at proper scale across various dpi/scaled monitors etc
            set_thread_cursor_creation_scaling (cursor_design_dpi());

            let sets = Self::build_sets() .expect ("error building cursor sets");

            let cursors: &'static Cursors = Box::leak ( Box::new (
                Cursors { enabled:Flag::default(), sets, req:Mutex::new(None), waker:Condvar::new() }
            ) );

            // now lets start our cursor-swap worker thread
            // we use a single-slot for swap requests so any new request will safely override any active 'flashing'
            thread::spawn ( || {
                // Cursor creation and application must use the same DPI context.
                utils::win_set_thread_dpi_aware();
                set_thread_cursor_creation_scaling (cursor_design_dpi());

                loop {
                    let Some (mut req) = cursors.wait_req (None) else { continue };
                    loop {
                        if let Some (flash) = req.flash {
                            cursors.sets[flash as usize].apply();
                            // (that way we can make do with just a single work slot for flash requests!)
                            if let Some (new_req) = cursors.wait_req (Some (Duration::from_millis(150))) {
                                req = new_req;
                                continue;
                            }
                            // flash duration timed out without being superseded, lets do the target swap
                        }
                        cursors.sets[req.target as usize].apply();
                        break;
                    }
                }
            });

            cursors
        })
    }

    // Block until a request is available, or (with a timeout) until it expires.
    fn wait_req (&self, timeout: Option<Duration>) -> Option<CursorRequest> {
        let mut slot = self.req.lock().unwrap();
        loop {
            if let Some (req) = slot.take() { return Some (req) }
            match timeout {
                None => slot = self.waker.wait (slot).unwrap(),
                Some (d) => {
                    let (s, t) = self.waker.wait_timeout (slot, d).unwrap();
                    slot = s;
                    if t.timed_out() { return slot.take() }
                }
            }
        }
    }

    pub fn set_swaps_enabled (&'static self, enable:bool) {
        // Note: because of how windows seems to refresh rendering etc ..
        // .. for the very first call, looks like swapping without delay right after the instantiation happened ..
        // .. will screw up the appearance of the cursors, (esp the ibeam middle is rendered black)
        // .. (almost as if it tried to downscale the cursor and rescaled back losing resolution)
        // .. (although it will fix itself for subsequent cursor swaps)
        // either way, if we swap cursors after at least 30ms+ delay (in my machine) seems to display everything as expected
        // hence the spawning with delay below before applying colored cursors upon enablement
        //
        if enable && !self.enabled.is_set() {
            thread::spawn (|| {
                thread::sleep (Duration::from_millis(100));
                self.req_swap (Normal, None);
            });
        }
        else if !enable && self.enabled.is_set() {
            self.req_swap (System, None);
        }
        // finally we can update the flags
        self.enabled.store(enable);
        tracing::info! ("Cursor Swap is set to : {}", enable);
    }
    pub fn is_enabled (&self) -> bool {
        self.enabled.is_set()
    }

    fn req_swap (&'static self, target:CursorStyle, flash:Option<CursorStyle>) {
        if self.enabled.is_clear() { return; }
        *self.req.lock().unwrap() = Some ( CursorRequest {target, flash} );
        self.waker.notify_one();
    }
    pub fn apply_sys  (&'static self) { self.req_swap (System,   Some(Flash)) }
    pub fn apply_norm (&'static self) { self.req_swap (Normal,   Some(Flash)) }
    pub fn apply_sfsc (&'static self) { self.req_swap (Sticky,   Some(Flash)) }
    pub fn apply_lfsc (&'static self) { self.req_swap (Latching, Some(Flash)) }

    pub fn apply_sfsc_w_norm_flash (&'static self) { self.req_swap (Sticky, Some(Normal)) }
    pub fn apply_sfsc_w_lfsc_flash (&'static self) { self.req_swap (Sticky, Some(Latching)) }

    /// Resets any system cursor customizations and reloads them from OS configs.
    /// Re-applies the accessibility base size first (undocumented action used by
    /// Windows Settings) so the scheme reload picks the correct frame regardless
    /// of the caller's DPI. Used for startup and exit/suspend.
    pub fn reset_system_cursors () { unsafe {
        utils::win_set_thread_dpi_aware();
        set_thread_cursor_creation_scaling (CURSOR_CREATION_SCALING_DEFAULT);
        let _ = SystemParametersInfoW ( SPI_SETCURSORSIZE, 0, Some (cursor_base_size() as usize as *mut _), SPIF_SENDCHANGE );
        let _ = SystemParametersInfoW ( SPI_SETCURSORS, 0, None, SPIF_SENDCHANGE );
    } }

    fn build_sets() -> Option<[CursorSet; 5]> {
        let target = cursor_target_size();
        let empty = Cursor { src: CursorSrc::Icon(0), sys_id: SYSTEM_CURSOR_ID(0) };

        // Phase 1: resolve each system cursor exactly once ..
        // .. parse the scheme's exact-size .cur frame if there is one, else fall back to an OS-loaded icon.
        let mut sys_cursors = Vec::with_capacity (CUR_SPECS.len());
        let mut frames = Vec::with_capacity (CUR_SPECS.len());
        for role in &CUR_SPECS {
            let frame = scheme_cursor_path (role.reg_name) .and_then (|path| parse_cur_frame (&path, target));
            let template = unsafe { match &frame {
                Some (f) => template_from_frame (f)?,
                None     => CursorSrc::Icon ( load_fallback_cursor (role.idc, role.reg_name, target)? .0 as isize),
            } };
            sys_cursors.push (Cursor { src: template, sys_id: role.ocr });
            frames.push (frame);
        }

        // Phase 2: derive each colorized set from those same frames/templates.
        // Templates stay for the life of the app; frames are dropped here.
        let mut sets = [CursorSet ([empty; 13]); 5];
        sets[0] = CursorSet (sys_cursors.clone().try_into().ok()?);
        for (set, color) in sets[1..].iter_mut().zip ([&NORM_COLOR, &SFSC_COLOR, &LFSC_COLOR, &FLASH_COLOR]) {
            for (crsr, (sys_cursor, frame)) in set.0.iter_mut().zip (sys_cursors.iter().zip (&frames)) {
                let template = match frame {
                    Some (f) => template_from_frame (&colorize_frame (f, color)?)?,
                    None => {
                        let CursorSrc::Icon (hicon) = sys_cursor.src else { unreachable!() };
                        CursorSrc::Icon (unsafe { colorize_cursor (&HICON (hicon as _), color)? } .0 as isize)
                    }
                };
                *crsr = Cursor { src: template, sys_id: sys_cursor.sys_id };
            }
        }
        Some (sets)
    }
}





// ---------------------------------------------------------------------------
// Cursor scheme / sizing helpers
// ---------------------------------------------------------------------------

fn wide (s:&str) -> Vec<u16> {
    OsStr::new(s) .encode_wide() .chain (std::iter::once(0)) .collect()
}

fn reg_get_dword (subkey:&str, value:&str) -> Option<u32> { unsafe {
    let (subkey, value) = (wide(subkey), wide(value));
    let mut data: u32 = 0;
    let mut cb = size_of::<u32>() as u32;
    let status = RegGetValueW (
        HKEY_CURRENT_USER,
        PCWSTR(subkey.as_ptr()),
        PCWSTR(value.as_ptr()),
        RRF_RT_REG_DWORD,
        None,
        Some ( &mut data as *mut _ as *mut core::ffi::c_void ),
        Some ( &mut cb as *mut u32 ),
    );
    (status == ERROR_SUCCESS) .then_some (data)
} }

fn reg_get_string (subkey:&str, value:&str) -> Option<String> { unsafe {
    let (subkey, value) = (wide(subkey), wide(value));
    let mut buf = vec![0u16; 512];
    let mut cb = (buf.len() * size_of::<u16>()) as u32;
    let status = RegGetValueW (
        HKEY_CURRENT_USER,
        PCWSTR(subkey.as_ptr()),
        PCWSTR(value.as_ptr()),
        REG_ROUTINE_FLAGS (RRF_RT_REG_SZ.0 | RRF_RT_REG_EXPAND_SZ.0),
        None,
        Some ( buf.as_mut_ptr() as *mut core::ffi::c_void ),
        Some ( &mut cb as *mut u32 ),
    );
    if status != ERROR_SUCCESS { return None }
    let chars = (cb as usize / size_of::<u16>()) .saturating_sub(1);
    Some ( String::from_utf16_lossy (&buf[..chars.min(buf.len())]) )
} }

/// The physical pixel size the shell actually draws system cursors with.
///
/// SM_CXCURSOR / GetCursorInfo report the default cursor size (32px scaled
/// by DPI), which ignores the accessibility pointer-size setting. The scheme's
/// .cur files carry one frame per DPI scale (e.g. 48, 72, 96, ...), and the
/// compositor picks the frame matching `CursorBaseSize * dpi / 96`.
fn cursor_metrics() -> (u32, i32, u32) {
    static METRICS : OnceLock<(u32, i32, u32)> = OnceLock::new();
    *METRICS.get_or_init (|| {
        let base = reg_get_dword (r"Control Panel\Cursors", "CursorBaseSize")
            .unwrap_or (32) .clamp (32, 256);
        let dpi = unsafe { GetDpiForSystem() } .max (96);
        let target = ((base as f64 * dpi as f64 / 96.0) .round() as i32) .clamp (32, 256);
        let design = (dpi.saturating_mul (base) / 32) .max (96);
        (base, target, design)
    })
}

// 96-based design DPI for the in-memory cursor bitmap, e.g. 288 for a 96px
// bitmap at 200% with CursorBaseSize=48. See SetThreadCursorCreationScaling:
// 96 = 100%, 144 = 150%, 192 = 200%, ...; the standard cursor base is 32px.
fn cursor_base_size()   -> u32 { cursor_metrics() .0 }
fn cursor_target_size() -> i32 { cursor_metrics() .1 }
fn cursor_design_dpi()  -> u32 { cursor_metrics() .2 }

/// Tell the OS what design DPI the in-memory cursor bitmaps are for. Without
/// this, SetSystemCursor treats the 96px bitmap as a standard-base cursor and
/// DWM renders it ~1.5x too large while the process lives. Resolved dynamically
/// so the app still starts on Windows versions without the API.
type CreationScalingFn = unsafe extern "system" fn(u32) -> u32;

fn set_thread_cursor_creation_scaling (dpi:u32) {
    static FN : OnceLock<Option<CreationScalingFn>> = OnceLock::new();
    let f = *FN.get_or_init (|| unsafe {
        GetModuleHandleW (windows::core::w!("user32.dll"))
            .ok()
            .and_then (|h| GetProcAddress (h, windows::core::s!("SetThreadCursorCreationScaling")))
            .map (|addr| std::mem::transmute::<_, CreationScalingFn> (addr))
    });
    if let Some (f) = f { unsafe { let _ = f (dpi); } }
}

/// The .cur/.ani file backing a system cursor in the current scheme, if any.
fn scheme_cursor_path (reg_name:&str) -> Option<String> {
    let path = reg_get_string (r"Control Panel\Cursors", reg_name)?;
    (!path.is_empty()) .then_some (path)
}

/// Fallback for roles without a directly parseable frame (e.g. .ani):
/// load the scheme's own file at the target size, else the built-in IDC_* cursor.
unsafe fn load_fallback_cursor (id:PCWSTR, reg_name:&str, target:i32) -> Option<HICON> { unsafe {
    if let Some (path) = scheme_cursor_path (reg_name) {
        let path_w = wide (&path);
        if let Ok (hc) = LoadImageW (None, PCWSTR(path_w.as_ptr()), IMAGE_CURSOR, target, target, LR_LOADFROMFILE) {
            if !hc.is_invalid() { return Some ( HICON (hc.0) ) }
        }
    }
    let hcursor = LoadImageW ( None, id, IMAGE_CURSOR, 0, 0, LR_SHARED | LR_DEFAULTSIZE ) .ok()?;
    (!hcursor .is_invalid()) .then_some (
        CopyImage ( hcursor, IMAGE_CURSOR, 0, 0, LR_COPYFROMRESOURCE ) .ok()
    ) .flatten() .map (|h| HICON (h.0))
} }






// ---------------------------------------------------------------------------
// Exact .cur frame loading + colorizing
// ---------------------------------------------------------------------------

#[derive (Debug, Clone)]
struct CursorFrame {
    w : i32, h : i32,
    hotspot_x : u32, hotspot_y : u32,
    bits : Vec<u8>,   // BGRA, top-down (what SetBitmapBits expects)
    mask : Vec<u8>,   // 1bpp rows, bottom-up, exactly as stored in the .cur
}

/// Parse the `sz`x`sz` 32bpp frame of a .cur file without `LoadImage`.
/// `LoadImage` quantizes the alpha ramp (26 vs 36 levels on the 96px EOA arrow),
/// which is visible as softer/jaggier edges after colorizing.
fn parse_cur_frame (path:&str, sz:i32) -> Option<CursorFrame> {
    // A .cur file starts with a six-byte header followed by one 16-byte
    // directory entry per size/DPI variant. Keep the original bytes so we can
    // select the exact frame Windows would use at the current cursor size.
    let data = std::fs::read(path) .ok()?;
    if data.len() < 6 || &data[0..2] != [0, 0] {
        return None
    }
    let count = u16::from_le_bytes ([data[4], data[5]]) as usize;
    if data.len() < 6 + 16 * count {
        return None
    }
    for i in 0..count {
        let o = 6 + 16 * i;
        // In the CUR directory, a zero width or height byte represents 256px.
        let w = if data[o] == 0 { 256 } else { data[o] as i32 };
        let h = if data[o+1] == 0 { 256 } else { data[o+1] as i32 };
        if w != sz || h != sz {
            continue
        }
        // CUR entries store the hotspot and the byte range of the embedded DIB.
        let hx = u16::from_le_bytes ([data[o+4], data[o+5]]) as u32;
        let hy = u16::from_le_bytes ([data[o+6], data[o+7]]) as u32;
        let nbytes = u32::from_le_bytes ([data[o+8], data[o+9], data[o+10], data[o+11]]) as usize;
        let off = u32::from_le_bytes ([data[o+12], data[o+13], data[o+14], data[o+15]]) as usize;
        if off + nbytes > data.len() {
            return None
        }
        let dib = &data[off .. off+nbytes];
        if dib.len() < 40 {
            return None
        }
        // We only decode uncompressed 32bpp frames here. Other encodings stay
        // on the LoadImage fallback path.
        let bi_size = u32::from_le_bytes ([dib[0], dib[1], dib[2], dib[3]]) as usize;
        let bpp = u16::from_le_bytes ([dib[14], dib[15]]);
        let comp = u32::from_le_bytes ([dib[16], dib[17], dib[18], dib[19]]);
        if bpp != 32 || comp != 0 {
            return None
        }
        let (wu, hu) = (w as usize, h as usize);
        let xor_len = wu * hu * 4;
        if bi_size + xor_len > dib.len() {
            return None
        }
        let xor = &dib[bi_size .. bi_size+xor_len];
        let mask_stride = ((wu + 31) / 32) * 4;
        let mask_off = bi_size + xor_len;
        if mask_off + mask_stride*hu > dib.len() {
            return None
        }
        // Preserve the stored 1bpp AND mask (DWORD-aligned rows) for the icon
        // constructor; its row order is already the bottom-up DIB order.
        let mask = dib[mask_off .. mask_off+mask_stride*hu] .to_vec();
        // .cur XOR rows are bottom-up; SetBitmapBits (as used by colorize_cursor)
        // works with the top-down buffer that GetBitmapBits produces.
        let mut rgba_topdown = vec![0u8; xor_len];
        let row = wu * 4;
        for y in 0..hu {
            let src = (hu - 1 - y) * row;
            rgba_topdown[y*row .. (y+1)*row] .copy_from_slice (&xor[src .. src+row]);
        }
        return Some ( CursorFrame { w, h, hotspot_x:hx, hotspot_y:hy, bits: rgba_topdown, mask } )
    }
    None
}

fn template_from_frame (frame:&CursorFrame) -> Option<CursorSrc> { unsafe {
    let (color, mask) = bitmaps_from_frame (frame)?;
    Some (CursorSrc::Bitmaps { color, mask, x: frame.hotspot_x, y: frame.hotspot_y })
} }

/// Materialize a frame into its two bitmaps. Handles are returned raw
/// (as `isize`) and intentionally never deleted: they are the long-lived
/// templates `Cursor::apply` builds fresh icons from on every swap.
unsafe fn bitmaps_from_frame (frame:&CursorFrame) -> Option<(isize, isize)> { unsafe {
    let color = CreateBitmap (frame.w, frame.h, 1, 32, None);
    if color.is_invalid() { return None }
    if SetBitmapBits (color, frame.bits.len() as u32, frame.bits.as_ptr() as _) == 0 {
        let _ = DeleteObject (color.into());
        return None
    }
    let mask = CreateBitmap (frame.w, frame.h, 1, 1, None);
    if mask.is_invalid() {
        let _ = DeleteObject (color.into());
        return None
    }
    SetBitmapBits (mask, frame.mask.len() as u32, frame.mask.as_ptr() as _);
    Some ((color.0 as isize, mask.0 as isize))
} }

fn luma (r:u8, g:u8, b:u8) -> f32 {
    // Rec.709 weights; only relative shading is needed, so no gamma handling.
    0.2126 * r as f32 + 0.7152 * g as f32 + 0.0722 * b as f32
}

/// Colorize only the cursor's chromatic (colored) pixels, scaling the target
/// color by each pixel's brightness relative to the fill. The fill itself maps
/// 1:1 to the target color, while anti-aliased / shaded edges keep their
/// relative darkness (a hard replacement makes near-black edge pixels glow).
fn colorize_pixels (buf:&mut [u8], rgb:&RGB) {
    let mut fill_luma = 1.0f32;
    for chunk in buf.chunks_exact(4) {
        let [b, g, r, _a] = chunk else { unreachable!() };
        if !(*r==*g && *g==*b) {
            fill_luma = fill_luma.max (luma (*r, *g, *b));
        }
    }
    for chunk in buf.chunks_exact_mut(4) {
        let [b, g, r, _a] = chunk else { unreachable!() };
        if !(*r==*g && *g==*b)  {
            let s = (luma (*r, *g, *b) / fill_luma) .clamp (0.0, 1.0);
            *r = (rgb.r as f32 * s) as u8;
            *g = (rgb.g as f32 * s) as u8;
            *b = (rgb.b as f32 * s) as u8;
        }
    }
}

fn colorize_frame (frame:&CursorFrame, rgb:&RGB) -> Option<CursorFrame> {
    let mut buf = frame.bits.clone();
    colorize_pixels (&mut buf, rgb);
    // The exact 96px .cur frame is an alpha cursor; a zero AND-mask matches the
    // working direct-frame path (and what the source frame contains anyway).
    Some ( CursorFrame {
        w: frame.w, h: frame.h,
        hotspot_x: frame.hotspot_x, hotspot_y: frame.hotspot_y,
        bits: buf, mask: vec![0u8; frame.mask.len()],
    } )
}





/// Fallback colorizer for icons that don't come from a parseable .cur frame.
unsafe fn colorize_cursor (hicon:&HICON, rgb:&RGB) -> Option<HICON> { unsafe {

    if hicon.is_invalid() { return None }

    let mut info = ICONINFO::default();
    if GetIconInfo (*hicon, &mut info as *mut _) .is_err() { return None }

    let mut bmp = BITMAP::default();
    let _ = GetObjectW ( HGDIOBJ (info.hbmColor.0), size_of::<BITMAP>() as i32, Some ( &mut bmp as *mut BITMAP as _) );
    let buf_size = bmp.bmWidth * bmp.bmHeight * 4;
    let mut buf = vec![0u8; buf_size as usize];
    let _ = GetBitmapBits (info.hbmColor, buf_size, buf.as_mut_ptr() as _);
    let _ = DeleteObject (info.hbmColor.into());

    colorize_pixels (&mut buf, rgb);

    let new_bitmap = CreateBitmap (bmp.bmWidth, bmp.bmHeight, 1,  32, None);
    if new_bitmap.is_invalid() {
        let _ = DeleteObject(info.hbmMask.into());
        return None
    }
    if SetBitmapBits (new_bitmap, buf_size as _, buf.as_ptr() as _) == 0 {
        let _ = DeleteObject(new_bitmap.into());
        let _ = DeleteObject(info.hbmMask.into());
        return None;
    }

    let new_icon_info = ICONINFO { hbmColor: new_bitmap, ..info };
    let new_icon = CreateIconIndirect (&new_icon_info) .ok();

    let _ = DeleteObject(new_bitmap.into());
    let _ = DeleteObject(info.hbmMask.into());

    new_icon .filter (|new_icon| !new_icon.is_invalid())

} }
