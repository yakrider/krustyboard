// Bluetooth peripheral battery .. one source for both classic and BLE devices
//
// Windows' bluetooth stack keeps a per-device *battery level* as a device property, and that is
// .. exactly what the settings app displays:
//   - classic audio (headsets) .. received over HFP HF-Indicators (battery in 10% steps)
//   - BLE devices .. received from the GATT battery service
// The property is not a documented DEVPKEY, but it is stable since windows 10 1803:
//   {104EA319-6EE2-4701-BD47-8DDBF425BBE5} 2 = level (byte), 7 = last update (filetime)
//
// We read it directly .. no GATT sessions, no radio traffic, no HID report parsing ..
// .. and then only keep devices that are *currently connected*, because the cached property
// .. survives a disconnect (a headset you used months ago still reports its old percentage).
//
// The connection check uses the device's AEP id (another property) with WinRT, which is a local
// .. query .. this also gives us the BLE 'appearance', i.e. the device type for the icon.
//
// All of this runs on one MTA worker thread (WinRT async needs it), and the status pump only
// .. reads the latest snapshot.


use std::sync::{LazyLock, Mutex};
use std::thread;
use std::time::Duration;

use windows::core::{HSTRING, PCWSTR};
use windows::Devices::Bluetooth::{BluetoothConnectionStatus, BluetoothDevice, BluetoothLEDevice};
use windows::Win32::Devices::DeviceAndDriverInstallation::{
    SetupDiDestroyDeviceInfoList, SetupDiEnumDeviceInfo, SetupDiGetClassDevsW,
    SetupDiGetDeviceInstanceIdW, SetupDiGetDevicePropertyW, SetupDiGetDeviceRegistryPropertyW,
    DIGCF_ALLCLASSES, DIGCF_PRESENT, SP_DEVINFO_DATA, SPDRP_FRIENDLYNAME,
};
use windows::Win32::Devices::Properties::{DEVPROP_TYPE_BYTE, DEVPROP_TYPE_STRING, DEVPROPTYPE};
use windows::Win32::Foundation::DEVPROPKEY;
use windows::Win32::System::WinRT::RO_INIT_MULTITHREADED;


/// battery level (byte) and last-update (filetime) .. see the module comment
const BATT_PROPKEY : DEVPROPKEY = DEVPROPKEY {
    fmtid: windows::core::GUID::from_u128 (0x104ea319_6ee2_4701_bd47_8ddbf425bbe5),
    pid: 0,
};
const BATT_LEVEL_PID : u32 = 2;

/// the device's association-endpoint id (e.g. "BluetoothLE#BluetoothLE<local>-<remote>")
const AEP_ID_PROPKEY : DEVPROPKEY = DEVPROPKEY {
    fmtid: windows::core::GUID::from_u128 (0x3b2ce006_5e61_4fde_bab8_9b8aac9b26df),
    pid: 8,
};

/// classic bluetooth service class ids that mean "audio/headset"
const AUDIO_SERVICE_IDS : [&str; 4] = [ "{0000111E", "{0000110B", "{0000110C", "{0000110E" ];

const NAME_SUFFIXES : [&str; 5] = [ " Hands-Free AG", " Hands-Free Audio", " Hands-Free", " Avrcp Transport", " Audio" ];

/// safety-net rescan interval .. device changes are pushed to us by WM_DEVICECHANGE, this is
/// .. only the fallback for anything we might miss
const POLL_INTERVAL : Duration = Duration::from_secs (20);

/// device changes arrive in bursts .. after the first one, keep waiting this long for the burst
/// .. to go quiet before scanning (so a connect storm costs one scan, not ten)
const BURST_SETTLE : Duration = Duration::from_millis (700);

/// the profile (and the battery value that comes with it) often lands a moment after the device
/// .. node does, so an event-triggered scan gets one delayed follow-up
const FOLLOWUP_DELAY : Duration = Duration::from_secs (5);


#[derive (Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind { Mouse, Keyboard, Gamepad, Headset, Other }

#[derive (Debug, Clone)]
pub struct BtBattery {
    pub name  : String,
    pub level : u8,
    pub kind  : Kind,
}

#[derive (Debug, Clone, Default)]
pub struct Stats {
    pub nodes        : usize,
    pub with_battery : usize,
    pub disconnected : usize,
    pub kept         : usize,
    pub error        : Option <String>,
}

#[derive (Debug, Clone, Default)]
pub struct Snapshot {
    pub devices : Vec <BtBattery>,
    pub stats   : Stats,
}

static SNAPSHOT : LazyLock <Mutex <Snapshot>> = LazyLock::new (|| Mutex::new (Snapshot::default()));
static STARTED  : LazyLock <Mutex <bool>> = LazyLock::new (|| Mutex::new (false));
/// set once the worker has stored its first scan .. (see start_worker)
static FIRST_SCAN_DONE : std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new (false);

/// wakeup for the worker .. (WM_DEVICECHANGE asks for an immediate rescan)
static RESCAN_LOCK : Mutex <()> = Mutex::new (());
static RESCAN_CV   : std::sync::Condvar = std::sync::Condvar::new();
static RESCAN_REQ  : std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new (false);


pub fn snapshot () -> Snapshot { SNAPSHOT.lock().unwrap() .clone() }


/// asks the worker to rescan right away .. (called on device-change notifications)
pub fn request_rescan () {
    use std::sync::atomic::Ordering;
    RESCAN_REQ.store (true, Ordering::Release);
    RESCAN_CV.notify_all();
}


/// starts the single worker thread that scans + checks connection state
///
/// Note that this waits (briefly) for the very first scan .. otherwise the pump that just started
/// .. the worker would publish an empty value, and the next poll is a whole interval away
pub fn start_worker () {
    {
        let mut started = STARTED.lock().unwrap();
        if *started {
            drop (started);
            wait_for_first_scan();
            return
        }
        *started = true;
    }
    thread::spawn (|| {
        unsafe {
            if let Err (err) = windows::Win32::System::WinRT::RoInitialize (RO_INIT_MULTITHREADED) {
                tracing::warn! ("[status/bt] RoInitialize(MTA) failed : {}", err);
                return
            }
        }
        // the initial scan .. (see the note above about why the caller waits for it)
        scan_and_store();
        FIRST_SCAN_DONE.store (true, std::sync::atomic::Ordering::Release);

        loop {
            let triggered = wait_for_trigger (POLL_INTERVAL);
            if triggered {
                // device changes arrive in bursts .. let them settle, so one storm is one scan
                while wait_for_trigger (BURST_SETTLE) {}
            }
            scan_and_store();

            if triggered {
                // the profile (and its battery value) can land after the node itself .. if no
                // .. further event arrives in the meantime, take one delayed follow-up reading
                if !wait_for_trigger (FOLLOWUP_DELAY) { scan_and_store() }
            }
        }
    } );
    wait_for_first_scan();
}


fn scan_and_store () {
    let snap = scan();
    if let Ok (mut guard) = SNAPSHOT.lock() { *guard = snap }
}


/// waits until a rescan is requested or the timeout expires .. true when it was a request
fn wait_for_trigger (timeout:Duration) -> bool {
    use std::sync::atomic::Ordering;
    let guard = RESCAN_LOCK.lock().unwrap();
    if RESCAN_REQ.swap (false, Ordering::AcqRel) { return true }
    let _guard = match RESCAN_CV.wait_timeout (guard, timeout) {
        Ok ((g, _timeout)) => g,
        Err (err) => err.into_inner() .0,
    };
    RESCAN_REQ.swap (false, Ordering::AcqRel)
}


/// bounded wait .. a wedged winrt call must never stall our startup
fn wait_for_first_scan () {
    use std::sync::atomic::Ordering;
    let deadline = std::time::Instant::now() + Duration::from_millis (1500);
    while !FIRST_SCAN_DONE.load (Ordering::Acquire) && std::time::Instant::now() < deadline {
        thread::sleep (Duration::from_millis (10));
    }
}


fn scan () -> Snapshot {
    let mut snap = Snapshot::default();
    for enumerator in [ "BTHENUM", "BTHLE" ] {
        let devices = match scan_enumerator (enumerator, &mut snap.stats) {
            Ok (d) => d,
            Err (err) => {
                snap.stats.error = Some (format! ("{}: {}", enumerator, err));
                Vec::new()
            }
        };
        for d in devices {
            if snap.devices.iter() .any (|e| e.name.eq_ignore_ascii_case (&d.name)) { continue }
            snap.devices.push (d);
            snap.stats.kept += 1;
        }
    }
    snap.devices.sort_by (|a, b| a.name.cmp (&b.name));
    snap
}


fn scan_enumerator (enumerator:&str, stats:&mut Stats) -> Result <Vec <BtBattery>, String> { unsafe {
    let mut out = Vec::new();
    let name_w : Vec <u16> = enumerator.encode_utf16() .chain (std::iter::once (0)) .collect();
    let dev_info = SetupDiGetClassDevsW (None, PCWSTR (name_w.as_ptr()), None, DIGCF_PRESENT | DIGCF_ALLCLASSES)
        .map_err (|e| e.to_string())?;

    let mut idx = 0u32;
    loop {
        let mut did = SP_DEVINFO_DATA {
            cbSize: std::mem::size_of::<SP_DEVINFO_DATA>() as u32,
            ..Default::default()
        };
        if SetupDiEnumDeviceInfo (dev_info, idx, &mut did) .is_err() { break }
        idx += 1;
        stats.nodes += 1;

        let Some (level) = read_byte_prop (dev_info, &did, &BATT_PROPKEY, BATT_LEVEL_PID) else { continue };
        if level > 100 { continue }
        stats.with_battery += 1;

        // the cached battery survives disconnects, so ask windows whether it is connected now
        let aep_id = read_string_prop (dev_info, &did, &AEP_ID_PROPKEY);
        let (connected, appearance) = match aep_id.as_deref() .map (|id| query_connection (id)) {
            Some (Ok (c)) => c,
            Some (Err (err)) => {
                tracing::debug! ("[status/bt] could not query connection state : {}", err);
                (false, None)
            }
            None => (false, None),
        };
        if !connected { stats.disconnected += 1; continue }

        let instance_id = device_instance_id (dev_info, &did) .unwrap_or_default();
        let name = friendly_name (dev_info, &did) .map (|n| strip_name_suffix (&n)) .unwrap_or (instance_id.clone());

        let kind = match appearance {
            Some (raw) => kind_from_appearance (raw),
            None => if AUDIO_SERVICE_IDS.iter() .any (|s| instance_id.contains (s)) { Kind::Headset } else { Kind::Other },
        };
        out.push (BtBattery { name, level, kind });
    }

    let _ = SetupDiDestroyDeviceInfoList (dev_info);
    Ok (out)
} }


/// asks winrt for this device's connection state .. (and its appearance, for BLE devices)
fn query_connection (aep_id:&str) -> Result <(bool, Option <u16>), String> {
    let id = HSTRING::from (aep_id);
    if aep_id.starts_with ("BluetoothLE") {
        let device = BluetoothLEDevice::FromIdAsync (&id) .and_then (|op| op.get()) .map_err (|e| e.to_string())?;
        let connected = device.ConnectionStatus() .map (|s| s == BluetoothConnectionStatus::Connected) .unwrap_or (false);
        let appearance = if connected { device.Appearance() .ok() .and_then (|a| a.RawValue() .ok()) } else { None };
        let _ = device.Close();
        Ok ((connected, appearance))
    } else {
        let device = BluetoothDevice::FromIdAsync (&id) .and_then (|op| op.get()) .map_err (|e| e.to_string())?;
        let connected = device.ConnectionStatus() .map (|s| s == BluetoothConnectionStatus::Connected) .unwrap_or (false);
        let _ = device.Close();
        Ok ((connected, None))
    }
}


/// bluetooth 'appearance': category << 6 | subcategory .. (0x0f is HID, whose subcategories are
/// .. the device kinds .. e.g. 0x03c2 is a mouse)
fn kind_from_appearance (raw:u16) -> Kind {
    match (raw >> 6, raw & 0x3f) {
        (0x0f, 0x01) => Kind::Keyboard,
        (0x0f, 0x02) => Kind::Mouse,
        (0x0f, 0x03) | (0x0f, 0x04) => Kind::Gamepad,
        _ => Kind::Other,
    }
}


fn read_byte_prop (
    dev_info:windows::Win32::Devices::DeviceAndDriverInstallation::HDEVINFO,
    did:&SP_DEVINFO_DATA,
    key:&DEVPROPKEY,
    pid:u32,
) -> Option <u8> { unsafe {
    let key = DEVPROPKEY { fmtid: key.fmtid, pid };
    let mut prop_type = DEVPROPTYPE::default();
    let mut buf = [0u8; 16];
    SetupDiGetDevicePropertyW (dev_info, did, &key, &mut prop_type, Some (&mut buf), None, 0) .ok()?;
    if prop_type != DEVPROP_TYPE_BYTE { return None }
    Some (buf [0])
} }


fn read_string_prop (
    dev_info:windows::Win32::Devices::DeviceAndDriverInstallation::HDEVINFO,
    did:&SP_DEVINFO_DATA,
    key:&DEVPROPKEY,
) -> Option <String> { unsafe {
    let mut prop_type = DEVPROPTYPE::default();
    let mut buf = [0u8; 512];
    SetupDiGetDevicePropertyW (dev_info, did, key, &mut prop_type, Some (&mut buf), None, 0) .ok()?;
    if prop_type != DEVPROP_TYPE_STRING { return None }
    let words : Vec <u16> = buf.chunks_exact (2) .map (|c| u16::from_le_bytes ([c[0], c[1]])) .take_while (|c| *c != 0) .collect();
    if words.is_empty() { return None }
    Some (String::from_utf16_lossy (&words))
} }


fn device_instance_id (
    dev_info:windows::Win32::Devices::DeviceAndDriverInstallation::HDEVINFO,
    did:&SP_DEVINFO_DATA
) -> Option <String> { unsafe {
    let mut buf = [0u16; 512];
    SetupDiGetDeviceInstanceIdW (dev_info, did, Some (&mut buf), None) .ok()?;
    let len = buf.iter() .position (|c| *c == 0) .unwrap_or (buf.len());
    Some (String::from_utf16_lossy (&buf [..len]))
} }


fn friendly_name (
    dev_info:windows::Win32::Devices::DeviceAndDriverInstallation::HDEVINFO,
    did:&SP_DEVINFO_DATA
) -> Option <String> { unsafe {
    let mut buf = [0u8; 1024];
    SetupDiGetDeviceRegistryPropertyW (dev_info, did, SPDRP_FRIENDLYNAME, None, Some (&mut buf), None) .ok()?;
    let words : Vec <u16> = buf.chunks_exact (2) .map (|c| u16::from_le_bytes ([c[0], c[1]])) .take_while (|c| *c != 0) .collect();
    if words.is_empty() { return None }
    Some (String::from_utf16_lossy (&words) .trim() .to_string())
} }


/// "U18 Hands-Free AG" -> "U18"
fn strip_name_suffix (name:&str) -> String {
    for suffix in NAME_SUFFIXES {
        if name.ends_with (suffix) {
            let trimmed = name [..name.len() - suffix.len()] .trim();
            if !trimmed.is_empty() { return trimmed.to_string() }
        }
    }
    name.to_string()
}




#[cfg (test)]
mod tests {
    /// diagnostic harness .. run with `cargo test --profile agent --bin krustyboard bt_batt -- --nocapture`
    #[test]
    fn dump_bt_batteries () {
        unsafe { let _ = windows::Win32::System::WinRT::RoInitialize (super::RO_INIT_MULTITHREADED); }
        let snap = super::scan();
        println! ("stats: {:?}", snap.stats);
        for d in &snap.devices { println! ("device: {:?}", d) }
    }

    /// diagnostic harness .. run with `cargo test --profile agent --bin krustyboard bt_batt -- --nocapture`
    /// the pump calls start_worker() and then snapshot() on its very first tick .. that snapshot
    /// .. must already have data, or the first push would publish an empty value
    #[test]
    fn first_snapshot_is_ready_after_start () {
        super::start_worker();
        let snap = super::snapshot();
        println! ("first snapshot .. {:?} .. {} device(s)", snap.stats, snap.devices.len());
        assert! (snap.stats.nodes > 0, "expected the first scan to have run");
        assert! (snap.stats.error.is_none(), "expected no scan error");
    }
}
