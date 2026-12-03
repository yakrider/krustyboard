#![allow (non_snake_case, non_upper_case_globals)]

use std::ops::Not;
use std::path::{Path, PathBuf};
use std::str::FromStr;
use std::sync::{Arc, LazyLock, Mutex, OnceLock, RwLock};
use std::time::SystemTime;
use std::{fs, io, time};

use tracing::{info, warn, Level};
use tracing::metadata::LevelFilter;
use tracing_appender::non_blocking;
use tracing_appender::non_blocking::WorkerGuard;
use tracing_appender::rolling::{RollingFileAppender, Rotation};
use tracing_subscriber::fmt::time::LocalTime;
use tracing_subscriber::prelude::*;
use tracing_subscriber::reload::Handle;
use tracing_subscriber::{reload, Layer, Registry};

use toml_edit::{DocumentMut, InlineTable, Item, Table, Value};

use crate::utils::Point;




#[derive (Debug, Clone)]
/// Deferred Executor sets up a deferred action until a (pushable/resettable) deadline has passed
pub struct DeferredExecutor {
    deadline : Arc <Mutex <SystemTime>>,
}

/// Action type to pass in to a DeferredExecutor
pub type Action = Arc < dyn Fn() + Send + Sync + 'static >;




#[derive (Debug)]
pub struct Config {
    pub toml     : RwLock <Option <DocumentMut>>,
    pub default  : DocumentMut,
    pub loglevel : RwLock <Option <Handle <LevelFilter, Registry>>>,
}





// first some module level helper functions ..

/// TOML distinguishes integers from floats, so read numeric values as either form
/// (e.g. a user writing `krusty_conf_version = 1` instead of `1.0` should still be read correctly)
fn item_as_float (item:&Item) -> Option <f32> {
    item.as_float() .map (|n| n as f32)
        .or_else (|| item.as_integer() .map (|n| n as f32))
}

/// Returns the directory of the currently running executable
fn get_app_dir () -> Option<PathBuf> {
    std::env::current_exe().ok() .and_then (|p| p.parent() .map (|p| p.to_path_buf()))
}

/// Checks whether a path is readonly .. note: this is not a good indicator of whether the path is writeable by a user
fn _is_writeable (path: &Path) -> bool {
    if let Ok(metadata) = fs::metadata(path) {
        metadata.permissions().readonly().not()
        // ^^ doesnt work .. its a direct read-only flag check, orthogonal to user-role based permissions
    } else { false }
}

/// Checks whether a path is writeable by the current user by attempting to open/create a file in write mode
fn is_writeable (path: &Path) -> bool {
    fs::OpenOptions::new().write(true).create(true).truncate(false).open(path).is_ok()
    // note that ^^ this is similar to 'touch' and will create an empty file if it doesnt exist
}

/// Returns the newest dated log file in the given directory (ignoring the rolling appender's 'latest' symlink)
fn get_newest_log_file (dir:&Path) -> Option <PathBuf> {
    fs::read_dir (dir) .ok()?
        .filter_map (|e| e.ok())
        .filter (|e| {
            let fname = e.file_name();
            let fname = fname.to_string_lossy();
            fname .starts_with ("KrustyBoard_log_")
                && fname .ends_with (".log")
                && fname .as_ref() != "KrustyBoard_log_latest_.log"
        })
        .filter_map (|e| e.metadata() .ok() .filter (|m| m.is_file()) .and_then (|m| m.modified() .ok()) .map (|t| (t, e.path())) )
        .max_by_key (|(t, _)| *t)
        .map (|(_, p)| p)
}

/// Converts an item into a regular (non-inline) toml table .. (or creates one if it wasnt table-like)
fn into_regular_table (item:&mut toml_edit::Item, implicit:bool) -> &mut Table {
    if !item.is_table() {
        let mut table = std::mem::take (item) .into_table() .unwrap_or_default();
        table.set_implicit (implicit);
        *item = toml_edit::Item::Table (table);
    }
    item.as_table_mut().unwrap()
}

/// Gets (creating as needed) the regular toml table for a given qbar grid-name.
/// Note that we're explicitly creating regular tables here rather than relying on the `toml["x"]["y"]` index-sugar,
/// since the sugar turns any missing nested items into inline tables .. we want proper `[qbar_grid.<grid-name>]` sections
/// (This also converts any inline tables written by older versions of the app)
fn get_qbar_grid_table <'a> (toml:&'a mut DocumentMut, grid_name:&str) -> &'a mut Table {
    let root = toml.as_table_mut();
    let qbar_grid_item = root .entry ("qbar_grid") .or_insert_with (|| {
        let mut table = Table::new();
        table.set_implicit(true);    // only the child [qbar_grid.<grid-name>] headers should be rendered
        toml_edit::Item::Table (table)
    });
    let qbar_grid = into_regular_table (qbar_grid_item, true);
    let grid_item = qbar_grid .entry (grid_name) .or_insert_with (toml_edit::table);
    into_regular_table (grid_item, false)
}


impl Config {

    pub fn instance () -> &'static Config {
        static INSTANCE: OnceLock <Config> = OnceLock::new();
        INSTANCE .get_or_init ( || {
            let conf = Config {
                toml    : RwLock::new (None),
                default : DocumentMut::from_str (include_str!("KrustyBoard.conf.toml")).unwrap(),
                // ^^ our KrustyBoard.conf.toml is at root of project, the include_str macro will load the contents at compile time
                loglevel : RwLock::new (None),
            };
            conf.load();
            conf
        } )
    }

    pub const CONF_FILE_NAME  : &'static str = "KrustyBoard.conf.toml";


    fn get_config_file (&self) -> Option<PathBuf> {
        let app_dir_loc = get_app_dir() .map (|p| p.join (Self::CONF_FILE_NAME));
        //tracing::debug! ("app_dir_loc: {:?}", app_dir_loc);
        //win_apis::write_win_dbg_string (&format!("KRUSTY : app_dir_loc: {:?}", &app_dir_loc));
        if app_dir_loc.as_ref() .is_some_and (|p| is_writeable(p)) {
            return app_dir_loc;
        }
        let app_data_dir = dirs::data_local_dir() .map (|p| p.join ("KrustyBoard"));
        if app_data_dir .as_ref() .is_some_and (|p| !p.exists()) {
            let _ = fs::create_dir (app_data_dir.as_ref().unwrap());
        }
        let app_data_dir_loc = app_data_dir .map (|p| p.join (Self::CONF_FILE_NAME));
        //tracing::debug! ("app_data_dir_loc: {:?}", app_data_dir_loc);
        //win_apis::write_win_dbg_string (&format!("KRUSTYBOARD : app_data_dir_loc: {:?}", &app_data_dir_loc));

        if app_data_dir_loc .as_ref() .is_some_and (|p| is_writeable(p)) {
            return app_data_dir_loc;
        }
        None
    }
    pub fn get_config_loc (&self) -> Option<PathBuf> {
        if let Some (conf_path) = self.get_config_file() {
            if let Some (conf_loc) = conf_path.parent() {
                return Some (conf_loc.to_path_buf());
        } }
        None
    }


    pub fn trigger_config_loc_open (&'static self) {
        if let Some(conf_loc) = self.get_config_loc() {
            if let Err (code) = crate::utils::shell_open_path (&conf_loc) {
                warn! ("[open-conf-loc] could not open {:?} (shell-execute code {})", conf_loc, code);
            }
        }
    }
    /// Opens the latest log file (the rolling appender's 'latest' symlink) in its default application
    pub fn trigger_log_file_open (&'static self) {
        let Some (log_loc) = self.get_config_loc() else {
            warn! ("[open-log] no usable log location");
            return
        };
        let latest_log = log_loc .join ("KrustyBoard_log_latest_.log");
        // note: we open the symlink's target rather than the symlink itself .. shell-execute refuses
        // .. symlink paths outright, and the appender rotates the link anyway, so the dated log is what we want to show
        let latest_target = fs::read_link (&latest_log) .ok()
            .map (|t| if t.is_absolute() { t } else { log_loc .join (t) });
        let Some (log_file) = latest_target .filter (|t| t.is_file()) .or_else (|| get_newest_log_file (&log_loc)) else {
            warn! ("[open-log] no log files found in {:?} .. opening the folder instead", log_loc);
            if let Err (code) = crate::utils::shell_open_path (&log_loc) {
                warn! ("[open-log] could not open the log folder either (shell-execute code {})", code);
            }
            return
        };
        info! ("[open-log] opening {:?}", log_file);
        if let Err (code) = crate::utils::shell_open_path (&log_file) {
            warn! ("[open-log] shell-open failed for {:?} (shell-execute code {})", log_file, code);
        }
    }
    pub fn trigger_config_file_edit (&'static self) {
        if let Some(conf_path) = self.get_config_file() {
            if let Err (code) = crate::utils::shell_open_path (&conf_path) {
                warn! ("[edit-config] could not open {:?} (shell-execute code {})", conf_path, code);
            }
        }
    }
    pub fn trigger_config_file_reset (&self) {
        self.toml.write().unwrap() .replace (self.default.clone());
        self.write_back_toml();
    }


    pub fn load (&self) {
        if let Some(conf_path) = self.get_config_file().as_ref() {
            if let Ok(cfg_str) = fs::read_to_string(conf_path) {
                if !cfg_str.trim().is_empty() {
                    if let Ok(toml) = DocumentMut::from_str(&cfg_str) {
                        // successfully read and parsed a writeable non-empty toml, we'll use that
                        self.toml.write().unwrap().replace(toml);
                        return
        }   }   }  }
        // there's no writeable location, or the file was empty, or we failed to read or parse it .. load default and write back
        self.trigger_config_file_reset();
    }

    pub fn _reload_log_level (&self) {
        // we'll revisit log-subscriber setup in case there was a switch from disabled to enabled
        // (but note we still want to have the initial setup_log_subscriber called direct from main first to keep around the flush guard)
        let _ = self.setup_log_subscriber();
        let log_level = self.get_log_level();
        warn! ("Setting log-level to {:?}", log_level.into_level());
        self.loglevel.write().unwrap().as_ref() .map (|h| {
            h.modify (|f| *f = log_level)
        } );
    }

    // ^^ todo .. this is weird .. looks like it was setup so logging could be switched to enabled later, but doing so doesnt save the guard
    // .. either check to ensure all's still well, or make it such that 'disabled' simply means log-level  error, or disallow runtime changes

    #[ allow (clippy::result_unit_err) ]
    pub fn setup_log_subscriber (&self) -> Result <WorkerGuard, ()> {
        // todo .. ^^ prob use actual errors, though little utility here

        if self.check_flag__logging_enabled().not() ||  self.loglevel.read().unwrap().is_some() {
            return Err(())
        }

        if let Some(log_loc) = self.get_config_loc() {

            let log_appender = RollingFileAppender::builder()
                .rotation(Rotation::DAILY)
                .filename_prefix("KrustyBoard_log_")
                .filename_suffix("log")
                .latest_symlink ("KrustyBoard_log_latest_.log")
                .max_log_files(7)
                .build(log_loc)
                .map_err (|_e| ())?;

            let (nb_log_appender, guard) = non_blocking (log_appender);

            let (level_filter, filter_handle) = reload::Layer::new(self.get_log_level());

            *self.loglevel.write().unwrap() = Some(filter_handle.clone());

            let timer = LocalTime::new ( ::time::format_description::parse_borrowed::<3> (
                "[year]-[month]-[day] [hour]:[minute]:[second].[subsecond digits:3]"
            ).unwrap() );

            let console_subscriber = tracing_subscriber::fmt::Layer::new()
                .with_ansi(true) .with_timer(timer.clone())
                .with_writer ( io::stderr.with_min_level(Level::WARN) .or_else(io::stdout) )
                .with_filter (LevelFilter::INFO);
                // note ^^ : an unfiltered console layer would make the combined max-level-hint indeterminate
                // .. which could disable static level filtering at runtime

            let file_subscriber = tracing_subscriber::fmt::Layer::new()
                .with_writer(nb_log_appender)
                .with_ansi(false) .with_timer(timer.clone()) .with_filter(level_filter);

            tracing_subscriber::registry() .with (file_subscriber) .with (console_subscriber) .init();

            return Ok(guard)
        }
        Err(())
    }


    fn write_back_toml (&self) {
        //tracing::debug! ("write_back_toml");
        let conf_path = self.get_config_file();
        if conf_path.is_none() { return }
        let _ = fs::write (
            conf_path.as_ref().unwrap(),
            self.toml.read().unwrap().as_ref() .map (|d| d.to_string()).unwrap_or_default()
        );
    }
    fn write_back_toml_if_changed (&'static self) {
        let conf_path = self.get_config_file();
        if conf_path.is_none() { return }
        let toml_str = self.toml.read().unwrap().as_ref() .map (|d| d.to_string()) .unwrap_or_default();
        let old_toml_str = fs::read_to_string (conf_path.as_ref().unwrap()) .unwrap_or_default();
        if toml_str != old_toml_str {
            let _ = fs::write (conf_path.as_ref().unwrap(), toml_str);
        }
    }
    /// Schedules a write-back of the toml config .. any subsequent calls within the deferral window
    /// simply push the deadline forward, and only the last action executes (i.e. batched/debounced writes)
    pub fn deferred_write_back_toml (&'static self) {
        static dfr_ex: LazyLock <DeferredExecutor> = LazyLock::new (DeferredExecutor::default);
        let action = Arc::new (move || self.write_back_toml_if_changed());
        dfr_ex .setup_deferred_action (action, time::Duration::from_millis(300));
    }



    fn check_flag (&self, flag_name:&str) -> bool {
        self.toml.read().unwrap().as_ref()
            .and_then (|t| t.get(flag_name))
            .and_then (|t| t.as_bool())
            .unwrap_or (self.default.get(flag_name).unwrap().as_bool().unwrap())
    }

    fn get_string (&self, key:&str) -> String {
        self.toml.read().unwrap().as_ref()
            .and_then (|t| t.get(key))
            .and_then (|t| t.as_str()) .map (|s| s.to_string())
            .unwrap_or ( self.default.get(key) .and_then (|t| t.as_str()) .map (|s| s.to_string()) .unwrap_or_default() )
    }



    // The Quick-bar action-grids are defined in code, and are identified in configs by their grid-name
    // .. entries are looked up under the [qbar_grid.<grid-name>] table .. if absent, the caller uses its code defaults
    // (Note that we return Options rather than falling back to defaults, as the grid names themselves are user-defined)

    pub fn read_conf__qbar_grid_visible (&self, grid_name:&str) -> Option <bool> {
        self.toml.read().unwrap() .as_ref()
            .and_then (|t| t.get("qbar_grid"))
            .and_then (|g| g.get(grid_name))
            .and_then (|e| e.get("visible"))
            .and_then (|v| v.as_bool())
    }
    pub fn read_conf__qbar_grid_pos (&self, grid_name:&str) -> Option <Point> {
        let toml = self.toml.read().unwrap();
        let grid = toml.as_ref() .and_then (|t| t.get("qbar_grid")) .and_then (|g| g.get(grid_name))?;
        let loc = grid .get("location")?;
        Some ( Point {
            x : loc .get("x") .and_then (|v| v.as_integer())? as i32,
            y : loc .get("y") .and_then (|v| v.as_integer())? as i32,
        } )
    }

    pub fn deferred_update_conf__qbar_grid_visible (&'static self, grid_name:&str, visible:bool) {
        if let Some(toml) = self.toml.write().unwrap().as_mut() {   // serves as re-entrancy guard too
            let grid = get_qbar_grid_table (toml, grid_name);
            grid ["visible"] = toml_edit::value (visible);
            self.deferred_write_back_toml();
        }
    }
    pub fn deferred_update_conf__qbar_grid_pos (&'static self, grid_name:&str, pos:Point) {
        if let Some(toml) = self.toml.write().unwrap().as_mut() {   // serves as re-entrancy guard too
            let mut loc = InlineTable::new();
            loc.insert ("x", Value::from (pos.x as i64));
            loc.insert ("y", Value::from (pos.y as i64));
            let grid = get_qbar_grid_table (toml, grid_name);
            grid ["location"] = toml_edit::value (Value::InlineTable (loc));
            self.deferred_write_back_toml();
        }
    }



    pub fn check_krusty_conf_version_match (&self) -> bool {
        let conf_version = self.toml.read().unwrap().as_ref().unwrap() .get("krusty_conf_version")
            .and_then (item_as_float) .unwrap_or_default();
        info! ("Using user conf KrustyBoard.conf.toml with version string : {:?}", conf_version);

        let default_conf_version = self.default.get("krusty_conf_version")
            .and_then (item_as_float) .unwrap_or_default();

        if conf_version != default_conf_version {
            warn! (" !!! WARNING !!! CONF VERSION MISMATCH : Expected {:?} .. Found {:?}", default_conf_version, conf_version);
            return false
        }
        true
    }


    pub fn check_flag__qbar_enabled (&self) -> bool {
        self.check_flag ("qbar_enabled")
    }
    pub fn check_flag__logging_enabled (&self) -> bool {
        self.check_flag ("logging_enabled")
    }
    pub fn get_log_level (&self) -> LevelFilter {
        if !self.check_flag__logging_enabled() {
            return LevelFilter::OFF;
        }
        match self.get_string("logging_level").as_str() {
            "TRACE" => LevelFilter::TRACE,
            "DEBUG" => LevelFilter::DEBUG,
            "WARN"  => LevelFilter::WARN,
            "ERROR" => LevelFilter::ERROR,
            "OFF"   => LevelFilter::OFF,
        //  "INFO"  => LevelFilter::INFO,
            _       => LevelFilter::INFO,
        }
    }


}




impl Default for DeferredExecutor {
    fn default () -> Self { Self::new() }
}
impl DeferredExecutor {

    pub fn new () -> Self {
        Self { deadline: Arc::new (Mutex::new (SystemTime::UNIX_EPOCH)) }
    }
    pub fn reset (&self) {
        *self.deadline.lock().unwrap() = SystemTime::UNIX_EPOCH;
    }
    pub fn set_deferral_dur (&self, dur:time::Duration) {
        if let Some(t) = SystemTime::now().checked_add(dur) {
            *self.deadline.lock().unwrap() = t
        }
    }
    pub fn add_deferral_dur (&self, dur:time::Duration) {
        let mut deadline = self.deadline.lock().unwrap();
        if let Some(t) = deadline.checked_add(dur) {
            *deadline = t
        }
    }
    pub fn is_reset (&self) -> bool {
        *self.deadline.lock().unwrap() == SystemTime::UNIX_EPOCH
    }
    pub fn is_due (&self) -> bool {
        let deadline = *self.deadline.lock().unwrap();
        deadline != SystemTime::UNIX_EPOCH && deadline < SystemTime::now()
    }

    fn check_defered_action (&self, action:Action) {
        // we'll check-and-reset atomically, (same logic as using reset/is_reset/is_due above, but under same lock)
        {
            let mut deadline = self.deadline.lock().unwrap();
            if *deadline == SystemTime::UNIX_EPOCH || *deadline >= SystemTime::now() {
                return
                // ^^ deadline was reset, or pushed forward (so its not due yet)
            }
            *deadline = SystemTime::UNIX_EPOCH;
        }
        action();
    }

    /// Sets up a deferred action which will only trigger after a deferrable deadline has passed.<br>
    /// Any subsequent calls to setup deferred action on this deadline will postpone this deadline (if pending).<br>
    /// When the deadline triggers, (only) the last set action will be executed.<br>
    /// Resetting a pending deadline effectively cancels any pending actions
    pub fn setup_deferred_action (&self, action:Action, delay:time::Duration) {
        // we simply set up a deadline and a thread to wake up and check
        self.set_deferral_dur(delay);
        let dfr_ex = self.clone();
        std::thread::spawn ( move || {
            std::thread::sleep (delay);
            dfr_ex.check_defered_action(action);
        } );
    }

}
