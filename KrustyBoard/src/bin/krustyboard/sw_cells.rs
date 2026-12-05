// User-level status-bar cells .. (the caching/batching/pipe plumbing lives in
// krustyboard::utils::sw_status, which knows nothing about what is being shown)
//
// Each cell is a `pump_*` fn called once per tick from the status ticker .. a cell that is only
// pushed on change can also call `sw_status::set` directly from wherever the change happens, and
// the next tick will batch it out.


use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{LazyLock, Mutex};
use std::time::{SystemTime, UNIX_EPOCH};

use krustyboard::utils::sw_status;
use nepdate::{Lang, NepaliDate};

mod bt_batt;
mod hid_batt;



/// the HID scan enumerates every collection, so it gets its own lazy cadence .. bluetooth values
/// .. are paced by bt_batt itself (20s fallback + WM_DEVICECHANGE pushes)
const HID_POLL_SECS : u64 = 20;

static HID_LAST_POLL : AtomicU64 = AtomicU64::new (0);
static HID_CACHE : LazyLock <Mutex <(Vec <hid_batt::BattDevice>, hid_batt::Stats)>> =
    LazyLock::new (|| Mutex::new ((Vec::new(), hid_batt::Stats::default())));

/// the last logged battery summary .. (so the log is informative without repeating every poll)
static BT_LAST_SIG : LazyLock <Mutex <String>> = LazyLock::new (|| Mutex::new (String::new()));


/// starts the battery sources .. (the first bluetooth scan)
pub fn start_batt_worker () {
    bt_batt::start_worker();
}

/// nudge the bluetooth battery scan .. (driven by the SysEv_DeviceChange sys-event)
pub fn request_bt_rescan () {
    bt_batt::request_rescan();
}


/// the per-tick pump handed to `sw_status::start_ticker`
pub fn pump () {
    pump_nepali_date();
    pump_bt_batt();
}



/// the nepali (bikram sambat) date .. concise on the bar, full date + weekday in the tooltip
/// (only re-sent when the date actually rolls over, since `set` ignores unchanged values)
fn pump_nepali_date () {
    let Ok (now) = time::OffsetDateTime::now_local() else { return };
    let Ok (bs) = NepaliDate::from_gregorian (now.year(), now.month().into(), now.day()) else { return };
    let (dd, mm, year) = (bs.day(), bs.month().number(), bs.year());
    let (wkday, month) = (bs.weekday().name(Lang::En), bs.month().name(Lang::En));
    let patro = nepdate_patro::info(bs);
    let tithi = patro.tithi() .map_or ("", |t| t.name(Lang::En));
    let holiday_str = if patro.is_public_holiday() {"\n (Public Holiday)"} else {""};
    let text = format! ("{month} {dd:02}");
    let desc  = format! ( "{year}/{mm}/{dd} - {wkday}\n{month} {dd}, {year} BS\n({tithi}){holiday_str}");
    sw_status::set ("krusty.bs_date", text, Some (desc));
}




/// device battery levels .. two sources:
///   - bluetooth (classic headsets and BLE peripherals) through windows' own cached battery
///     property .. this is the same value the windows settings app shows (bt_batt)
///   - HID peripherals exposing the standard "battery strength" usage page (non-bluetooth mice)
/// The bar gets compact icons, and the tooltip one line per device
fn pump_bt_batt () {
    // bluetooth values are paced by the worker (20s fallback, plus immediate rescans on
    // .. WM_DEVICECHANGE) .. reading its snapshot is cheap, so we simply mirror it every tick
    bt_batt::start_worker();
    let bt = bt_batt::snapshot();

    // the HID enumeration is the only expensive part, so it keeps the lazy cadence
    let now = SystemTime::now() .duration_since (UNIX_EPOCH) .map (|d| d.as_secs()) .unwrap_or (0);
    let (hid_devices, hid_stats) = {
        let mut cache = HID_CACHE.lock().unwrap();
        if now.saturating_sub (HID_LAST_POLL.load (Ordering::Relaxed)) >= HID_POLL_SECS {
            HID_LAST_POLL.store (now, Ordering::Relaxed);
            *cache = hid_batt::read_batteries();
        }
        cache.clone()
    };

    let mut compact : Vec <String> = Vec::new();
    let mut tip     : Vec <String> = Vec::new();

    for d in &bt.devices {
        let (txt, ico) = bt_info (d.kind);
        compact.push (format! ("{} {}%", ico, d.level));
        tip.push (format! ("{} ({}) — {}%", d.name, txt, d.level));
    }
    for d in &hid_devices {
        if bt.devices.iter() .any (|b| b.name.eq_ignore_ascii_case (&d.name)) { continue }
        // ^^ the bluetooth pass already covers this device if it's a bluetooth one
        let (txt, ico) = hid_info (d.kind);
        compact.push (format! ("{} {}%", ico, d.level));
        tip.push (format! ("{} ({}) — {}%", d.name, txt, d.level));
    }

    // one line per *change* .. so a missing battery can be diagnosed from the log, without noise
    let sig = format! (
        "bt[nodes={} battery={} disconnected={} kept={} err={:?}] hid[collections={} caps={} ok={}] devices={:?}",
        bt.stats.nodes, bt.stats.with_battery, bt.stats.disconnected, bt.stats.kept, bt.stats.error,
        hid_stats.collections, hid_stats.battery_caps, hid_stats.read_ok,
        compact
    );
    {
        let mut last = BT_LAST_SIG.lock().unwrap();
        if *last != sig {
            tracing::info! ("[status/bt] {}", sig);
            *last = sig;
        }
    }

    sw_status::set ("krusty.bt_batt", compact.join (" "), (!tip.is_empty()) .then_some (tip.join ("\n")));
}


fn bt_info (kind:bt_batt::Kind) -> (&'static str, &'static str) {
    match kind {
        bt_batt::Kind::Mouse    => ("mouse",    "🖰 " ),
        bt_batt::Kind::Keyboard => ("keyboard", "⌨"   ),
        bt_batt::Kind::Gamepad  => ("gamepad",  "🎮"  ),
        bt_batt::Kind::Headset  => ("headset",  "🎧"  ),
        bt_batt::Kind::Other    => ("device",   "🔋"  ),
    }
}

fn hid_info (kind:hid_batt::DeviceKind) -> (&'static str, &'static str) {
    match kind {
        hid_batt::DeviceKind::Mouse    => ( "mouse",    "🖰" ),
        hid_batt::DeviceKind::Keyboard => ( "keyboard", "⌨" ),
        hid_batt::DeviceKind::Other    => ( "device",   "🔋" ),
    }
}
