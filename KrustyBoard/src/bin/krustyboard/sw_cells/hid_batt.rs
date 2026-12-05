// HID battery-strength reader for the status-bar cell ..
//
// We only handle the standard HID battery usage: Usage Page 0x06 (Generic Device Controls) and
// .. Usage 0x20 (Battery Strength), which is what battery-powered mice/keyboards expose .. (both
// .. bluetooth and 2.4GHz-dongle ones). Devices that only report battery through vendor protocols
// .. (Logitech HID++, some gaming mice) simply won't show up here.
//
// The value is usually in a feature report, but some devices put it in an input report .. we try
// .. feature first, then the last input report (HidD_GetInputReport is synchronous, so we never
// .. block waiting for device traffic).


use std::collections::HashMap;
use std::sync::{LazyLock, Mutex};

use windows::core::{HSTRING, PCWSTR};
use windows::Win32::Devices::DeviceAndDriverInstallation::{
    SetupDiDestroyDeviceInfoList, SetupDiEnumDeviceInterfaces, SetupDiGetClassDevsW,
    SetupDiGetDeviceInterfaceDetailW, DIGCF_DEVICEINTERFACE, DIGCF_PRESENT,
    SP_DEVICE_INTERFACE_DATA, SP_DEVICE_INTERFACE_DETAIL_DATA_W,
};
use windows::Win32::Devices::HumanInterfaceDevice::{
    HidD_GetFeature, HidD_GetHidGuid, HidD_GetInputReport, HidD_GetPreparsedData, HidD_GetProductString,
    HidD_FreePreparsedData, HidP_GetCaps, HidP_GetUsageValue, HidP_GetValueCaps, HidP_Input,
    HidP_Feature, HIDP_CAPS, HIDP_REPORT_TYPE, HIDP_STATUS_SUCCESS, HIDP_VALUE_CAPS, PHIDP_PREPARSED_DATA,
};
use windows::Win32::Foundation::{CloseHandle, GENERIC_READ, GENERIC_WRITE, HANDLE};
use windows::Win32::Storage::FileSystem::{
    CreateFileW, FILE_FLAGS_AND_ATTRIBUTES, FILE_SHARE_READ, FILE_SHARE_WRITE, OPEN_EXISTING,
};


const USAGE_PAGE_GENERIC_DEVICE_CONTROLS : u16 = 0x0006;
const USAGE_BATTERY_STRENGTH            : u16 = 0x0020;

const USAGE_PAGE_GENERIC_DESKTOP : u16 = 0x0001;
const USAGE_MOUSE                : u16 = 0x0002;
const USAGE_KEYBOARD             : u16 = 0x0006;


#[derive (Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeviceKind { Mouse, Keyboard, Other }

#[derive (Debug, Clone)]
pub struct BattDevice {
    pub name  : String,
    pub level : u8,
    pub kind  : DeviceKind,
}

/// what the enumeration actually saw .. (logged, so a missing battery is diagnosable)
#[derive (Debug, Default, Clone, Copy)]
pub struct Stats {
    pub collections   : usize,
    pub battery_caps  : usize,
    pub read_ok       : usize,
}

/// so each collection is described only once in the log, rather than every poll
static LOGGED : LazyLock <Mutex <Vec <String>>> = LazyLock::new (|| Mutex::new (Vec::new()));


fn log_once (key:&str) -> bool {
    let mut logged = LOGGED.lock().unwrap();
    if logged.iter() .any (|k| k == key) { return false }
    logged.push (key.to_string());
    true
}


/// enumerates present HID collections and reads whichever ones expose a battery strength value
pub fn read_batteries () -> (Vec <BattDevice>, Stats) { unsafe {

    let mut stats = Stats::default();

    // the same physical device shows up as several collections (mouse + consumer + battery etc),
    // .. so we keep the best reading per product name
    let mut found : HashMap <String, BattDevice> = HashMap::new();

    let hid_guid = HidD_GetHidGuid();
    let dev_info = match SetupDiGetClassDevsW (Some (&hid_guid), PCWSTR::null(), None, DIGCF_PRESENT | DIGCF_DEVICEINTERFACE) {
        Ok (h) => h,
        Err (err) => {
            tracing::warn! ("[status/bt] could not enumerate HID devices : {}", err);
            return (Vec::new(), stats)
        }
    };

    let mut idx = 0u32;
    loop {
        let mut iface = SP_DEVICE_INTERFACE_DATA {
            cbSize: std::mem::size_of::<SP_DEVICE_INTERFACE_DATA>() as u32,
            ..Default::default()
        };
        // enumeration fails once there are no more interfaces
        if SetupDiEnumDeviceInterfaces (dev_info, None, &hid_guid, idx, &mut iface) .is_err() { break }
        idx += 1;
        stats.collections += 1;

        let Some (path) = device_interface_path (dev_info, &iface) else { continue };
        let Some ((name, kind, has_caps, level)) = read_one (&path) else { continue };

        if has_caps { stats.battery_caps += 1 }
        let Some (level) = level else { continue };
        stats.read_ok += 1;

        match found.get_mut (&name) {
            Some (existing) if existing.level >= level => {}
            Some (existing) => { existing.level = level; existing.kind = kind; }
            None => { found.insert (name.clone(), BattDevice { name, level, kind }); }
        }
    }

    let _ = SetupDiDestroyDeviceInfoList (dev_info);

    let mut devices : Vec <BattDevice> = found.into_values() .collect();
    devices.sort_by (|a, b| a.name.cmp (&b.name));
    (devices, stats)
} }


/// the `\\?\hid#...` device path for one interface
fn device_interface_path (
    dev_info:windows::Win32::Devices::DeviceAndDriverInstallation::HDEVINFO,
    iface:&SP_DEVICE_INTERFACE_DATA
) -> Option <String> { unsafe {
    // first call just reports the size we need
    let mut required = 0u32;
    let _ = SetupDiGetDeviceInterfaceDetailW (dev_info, iface, None, 0, Some (&mut required), None);
    if required < std::mem::size_of::<SP_DEVICE_INTERFACE_DETAIL_DATA_W>() as u32 { return None }

    let mut buf = vec![0u8; required as usize];
    let detail = buf.as_mut_ptr() as *mut SP_DEVICE_INTERFACE_DETAIL_DATA_W;
    (*detail).cbSize = std::mem::size_of::<SP_DEVICE_INTERFACE_DETAIL_DATA_W>() as u32;
    SetupDiGetDeviceInterfaceDetailW (dev_info, iface, Some (detail), required, None, None) .ok()?;

    // the path is the trailing wide string .. (read it until the nul terminator)
    let path_ptr = (*detail).DevicePath.as_ptr();
    let mut len = 0usize;
    while *path_ptr.add (len) != 0 { len += 1 }
    let path = std::slice::from_raw_parts (path_ptr, len);
    Some (String::from_utf16_lossy (path))
} }


/// opens one collection and reads its battery value, if it has one
fn read_one (path:&str) -> Option <(String, DeviceKind, bool, Option <u8>)> { unsafe {
    let path_h = HSTRING::from (path);
    let handle = CreateFileW (
        &path_h,
        (GENERIC_READ | GENERIC_WRITE) .0,
        FILE_SHARE_READ | FILE_SHARE_WRITE,
        None,
        OPEN_EXISTING,
        FILE_FLAGS_AND_ATTRIBUTES::default(),
        None,
    ) .or_else (|_| CreateFileW (
        &path_h,
        GENERIC_READ.0,
        FILE_SHARE_READ | FILE_SHARE_WRITE,
        None,
        OPEN_EXISTING,
        FILE_FLAGS_AND_ATTRIBUTES::default(),
        None,
    )) .ok()?;

    let result = read_one_handle (handle, path);
    let _ = CloseHandle (handle);
    result
} }


fn read_one_handle (handle:HANDLE, path:&str) -> Option <(String, DeviceKind, bool, Option <u8>)> { unsafe {
    let mut preparsed = PHIDP_PREPARSED_DATA::default();
    if !HidD_GetPreparsedData (handle, &mut preparsed) {
        if log_once (path) { tracing::debug! ("[status/bt] {} .. could not get preparsed data", short_path (path)) }
        return None
    }
    let mut caps = HIDP_CAPS::default();
    let status = HidP_GetCaps (preparsed, &mut caps);
    if status != HIDP_STATUS_SUCCESS {
        let _ = HidD_FreePreparsedData (preparsed);
        if log_once (path) { tracing::debug! ("[status/bt] {} .. HidP_GetCaps failed", short_path (path)) }
        return None
    }

    let kind = match (caps.UsagePage, caps.Usage) {
        (USAGE_PAGE_GENERIC_DESKTOP, USAGE_MOUSE)    => DeviceKind::Mouse,
        (USAGE_PAGE_GENERIC_DESKTOP, USAGE_KEYBOARD) => DeviceKind::Keyboard,
        _                                            => DeviceKind::Other,
    };

    // feature reports first, then the last input report
    let feature_cap = find_batt_cap (preparsed, &caps, HidP_Feature);
    let input_cap   = find_batt_cap (preparsed, &caps, HidP_Input);
    let level = feature_cap.as_ref() .and_then (|cap| read_batt (handle, preparsed, &caps, HidP_Feature, cap))
        .or_else (|| input_cap.as_ref() .and_then (|cap| read_batt (handle, preparsed, &caps, HidP_Input, cap)));

    let name = product_name (handle);
    let _ = HidD_FreePreparsedData (preparsed);

    if log_once (path) {
        tracing::debug! (
            "[status/bt] {} .. name={:?} top-usage={:04x}/{:04x} battery-caps(feature={} input={}) level={:?}",
            short_path (path), name, caps.UsagePage, caps.Usage,
            feature_cap.is_some(), input_cap.is_some(), level
        );
    }

    if level.is_some_and (|v| v > 100) { return None }
    let has_caps = feature_cap.is_some() || input_cap.is_some();
    Some ((name.unwrap_or_else (|| "HID device".to_string()), kind, has_caps, level.map (|v| v as u8)))
} }


/// looks for the battery-strength value cap in the given report type
fn find_batt_cap (preparsed:PHIDP_PREPARSED_DATA, caps:&HIDP_CAPS, report_type:HIDP_REPORT_TYPE) -> Option <HIDP_VALUE_CAPS> { unsafe {
    // the caps struct already tells us how many value caps each report type has
    let max = match report_type {
        HidP_Feature => caps.NumberFeatureValueCaps,
        HidP_Input   => caps.NumberInputValueCaps,
        _            => 0,
    };
    if max == 0 { return None }

    let mut arr = vec![HIDP_VALUE_CAPS::default(); max as usize];
    let mut len = max;
    let status = HidP_GetValueCaps (report_type, arr.as_mut_ptr(), &mut len, preparsed);
    if status != HIDP_STATUS_SUCCESS { return None }
    arr.truncate (len as usize);
    arr.into_iter() .find (is_battery_cap)
} }


fn is_battery_cap (cap:&HIDP_VALUE_CAPS) -> bool { unsafe {
    if cap.UsagePage != USAGE_PAGE_GENERIC_DEVICE_CONTROLS { return false }
    if cap.IsRange {
        cap.Anonymous.Range.UsageMin <= USAGE_BATTERY_STRENGTH
            && cap.Anonymous.Range.UsageMax >= USAGE_BATTERY_STRENGTH
    } else {
        cap.Anonymous.NotRange.Usage == USAGE_BATTERY_STRENGTH
    }
} }


fn read_batt (
    handle:HANDLE,
    preparsed:PHIDP_PREPARSED_DATA,
    caps:&HIDP_CAPS,
    report_type:HIDP_REPORT_TYPE,
    cap:&HIDP_VALUE_CAPS,
) -> Option <u32> { unsafe {
    let report_len = match report_type {
        HidP_Feature => caps.FeatureReportByteLength as usize,
        _            => caps.InputReportByteLength as usize,
    };
    if report_len == 0 { return None }

    let mut buf = vec![0u8; report_len];
    // for devices with numbered reports, the first byte of the buffer must carry the report id
    // .. before the call .. (this is the classic gotcha for HidD_GetFeature / HidD_GetInputReport)
    if cap.ReportID != 0 { buf [0] = cap.ReportID }
    let ok = match report_type {
        HidP_Feature => HidD_GetFeature (handle, buf.as_mut_ptr() as *mut _, report_len as u32),
        _            => HidD_GetInputReport (handle, buf.as_mut_ptr() as *mut _, report_len as u32),
    };
    if !ok { return None }

    let mut value = 0u32;
    let status = HidP_GetUsageValue (
        report_type,
        USAGE_PAGE_GENERIC_DEVICE_CONTROLS,
        Some (cap.LinkCollection),
        USAGE_BATTERY_STRENGTH,
        &mut value,
        preparsed,
        &buf,
    );
    if status != HIDP_STATUS_SUCCESS { return None }
    Some (value)
} }


fn product_name (handle:HANDLE) -> Option <String> { unsafe {
    let mut buf = [0u16; 256];
    if !HidD_GetProductString (handle, buf.as_mut_ptr() as *mut _, (buf.len() * 2) as u32) { return None }
    let len = buf.iter().position (|c| *c == 0) .unwrap_or (buf.len());
    if len == 0 { return None }
    Some (String::from_utf16_lossy (&buf [..len]) .trim() .to_string())
} }


/// a log-friendly tail of the device path .. (the full path is long and noisy)
fn short_path (path:&str) -> String {
    let tail : String = path.chars() .rev() .take (48) .collect::<Vec<char>>() .into_iter() .rev() .collect();
    tail
}




#[cfg (test)]
mod tests {
    /// diagnostic harness .. run with `cargo test --profile agent --bin krustyboard hid_batt -- --nocapture`
    #[test]
    fn dump_batteries () {
        let (devices, stats) = super::read_batteries();
        println! ("stats: {:?}", stats);
        for d in &devices { println! ("device: {:?}", d) }
    }

}

