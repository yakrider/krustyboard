
use std::sync::{Mutex, OnceLock, LazyLock};
use std::time::Instant;
use std::collections::HashMap;

use include_dir::{include_dir, Dir};
use strum::{EnumIter, IntoEnumIterator};

use crate::*;
use QbarCellEv_T::*;



// we'll include all the icons in our 'assets' dir
static ASSETS: Dir<'_> = include_dir!("$CARGO_MANIFEST_DIR/assets");


// we'll track pointer hover state over qbar media-cell to dynamically update its icons
static MEDIA_HOVERED : LazyLock <Flag> = LazyLock::new (Flag::default);


struct Icons {
    _private : (),
    bright     : Option <Icon>,
    volume     : Option <Icon>,
    tracks     : Option <Icon>,
    scrub      : Option <Icon>,
    switche    : Option <Icon>,
    sw_blind   : Option <Icon>,
    tabs       : Option <Icon>,
    tabs_blind : Option <Icon>,
    refresh    : Option <Icon>,
    min_back   : Option <Icon>,
    arrows     : Option <Icon>,
    diff       : Option <Icon>,
    darken_pg  : Option <Icon>,
    darken_im  : Option <Icon>,
}


/// we maintain a static icon registry, but it can only be loaded once egui ctx is availble at runtime
/// (to allow advance setup of the cells/grid, runtime icon access is via pre supplied selection closures)
static ICONS : OnceLock <Icons> = OnceLock::new();


fn init_icons (ctx: &egui::Context) {

    let load = |id: &str, src: &str, width: u32, height: u32| {
        let sz_hint = egui::Vec2::new (width as f32, height as f32);
        ASSETS.get_file (src) .and_then (|f| Icon::load (ctx, id, sz_hint, f))
    };

    ICONS .get_or_init ( ||  Icons {
        _private :  (),
        bright     :  load ( "brightness",  "brightness-01-2.png",  24,  24 ),
        volume     :  load ( "volume",      "volume-01-2.png",      18,  18 ),
        tracks     :  load ( "play-pause",  "play-pause-01-2.png",  14,  14 ),
        scrub      :  load ( "scrub-fwd",   "scrub-fwd-01-2.png",   18,  18 ),
        switche    :  load ( "switche",     "switche-01-2.png",     18,  18 ),
        sw_blind   :  load ( "sw-blind",    "sw-blind-01-2.png",    28,  16 ),
        tabs       :  load ( "tabs",        "tabs-03-2.png",        26,  14 ),
        tabs_blind :  load ( "tabs-blind",  "tabs-blind-03-2.png",  36,  16 ),
        refresh    :  load ( "refresh",     "refresh-01-2.png",     16,  16 ),
        min_back   :  load ( "min_back",    "min-back-03-2.png",    20,  20 ),
        arrows     :  load ( "arrows",      "arrows-01-2.png",      20,  20 ),
        diff       :  load ( "diff",        "diff-02-h40-2.png",    30,  20 ),
        darken_pg  :  load ( "darken_pg",   "darken-pg-03-3.png",   36,  24 ),
        darken_im  :  load ( "darken_im",   "darken-im-03-2.png",   36,  24 ),
    } );

}




#[derive (Copy, Clone, Eq, PartialEq, Hash, EnumIter)]
enum Cell_T {
    Empty,
    Media,
    Switche,
    SwitcheBlind,
    Tabs,
    TabsBlind,
    Brightness,
    Arrows,
    Refresh,
    MinBack,
    Diff,
    PageDark,
    ImageDark,
    TvYToggle,
}

impl Cell_T {
    /// we'll derive ids from enum ordering, but leave the first slot for invalid/'none'
    fn id (self) -> QbarCellId {
        QbarCellId::wrapped (self as u32 + 1)
    }
}





/// sets up cell-combos, builds the cells, defines the grids, then registers the get-grid-fn with qbar
pub fn setup_qbar_grid (k:KR) {

    use Cell_T::*;

    let conf = config::Config::instance();


    // lets first rgister the setup-fn for qbar so it can pass us the egui-ctx at startup .. which we need to load icon textures
    let grid_setup_fn = |ctx: &egui::Context| { init_icons(ctx) };
    k.qbar.register_grid_setup_fn (Box::new (grid_setup_fn));


    // now, setting up the combos for qbar cell actions only needs the id, so we could do that before even making the cells!
    // (the enum matching construction is simply to have the compiler guard for exhaustiveness)
    Cell_T::iter() .for_each (|c| match c {
        Empty        => {},
        Media        => setup_combos__media         (c.id(), k),
        Switche      => setup_combos__switche       (c.id(), k),
        SwitcheBlind => setup_combos__switche_blind (c.id(), k),
        Tabs         => setup_combos__tabs          (c.id(), k),
        TabsBlind    => setup_combos__tabs_blind    (c.id(), k),
        Brightness   => setup_combos__brightness    (c.id(), k),
        Arrows       => setup_combos__arrows        (c.id(), k),
        Refresh      => setup_combos__refresh       (c.id(), k),
        MinBack      => setup_combos__min_back      (c.id(), k),
        Diff         => setup_combos__diff          (c.id(), k),
        PageDark     => setup_combos__page_dark     (c.id(), k),
        ImageDark    => setup_combos__image_dark    (c.id(), k),
        TvYToggle    => setup_combos__tv_y_toggle   (c.id(), k),
    } );


    // now lets set up some helper fns to build our cells and grids
    fn cell (c: Cell_T,  label: Option<Label>, icon_fn: Option<IconFn>, indicator: Option<IndicatorFn>) -> Arc <ActionCell> {
        Arc::new ( ActionCell { cell_id : c.id(), label, icon_fn, indicator } )
    }
    fn icon_fn (sel: impl Fn (&Icons) -> &Option <Icon> + Send + Sync + 'static) -> IconFn {
        Arc::new (move || {
            let icons = ICONS .get() .expect ("icons are loaded at egui start, and only accessed at render time");
            (sel)(icons) .as_ref()
        })
    }
    fn label (l: &str) -> Option<Label> { Some (Label::new (l)) }

    // media cell's icon is dynamic based on modkey and hovering states
    let media_cell_icon_fn = || icon_fn ( |icons| {
        match (MEDIA_HOVERED.is_set(), k.ks.mod_keys.caps.down.is_set(), k.ks.mod_keys.some_shift_down()) {
            (true, true, false) => &icons.tracks,
            (true,    _,  true) => &icons.scrub,
            (   _,    _,     _) => &icons.volume,
        }
    } );

    // for the brightness cell, we have indicator for when a krusty dimming overlay is active
    let br_cell_indc_fn = || Arc::new (|| k.overlay.is_active());

    // now we'll construct all the cells
    let cells : HashMap <Cell_T, Arc<ActionCell>> = {
        Cell_T::iter() .map (|c|
            (c, match c {
                Empty        => cell (c, None, None, None),
                Media        => cell (c, label ("Media"        ),  Some (media_cell_icon_fn()       ),  None),
                Switche      => cell (c, label ("Switche"      ),  Some (icon_fn (|i| &i.switche   )),  None),
                SwitcheBlind => cell (c, label ("Switche Blind"),  Some (icon_fn (|i| &i.sw_blind  )),  None),
                Tabs         => cell (c, label ("Tabs"         ),  Some (icon_fn (|i| &i.tabs      )),  None),
                TabsBlind    => cell (c, label ("Tabs Blind"   ),  Some (icon_fn (|i| &i.tabs_blind)),  None),
                Brightness   => cell (c, label ("Brightness"   ),  Some (icon_fn (|i| &i.bright    )),  Some (br_cell_indc_fn())),
                Arrows       => cell (c, label ("Arrows"       ),  Some (icon_fn (|i| &i.arrows    )),  None),
                Refresh      => cell (c, label ("Refresh"      ),  Some (icon_fn (|i| &i.refresh   )),  None),
                MinBack      => cell (c, label ("MinBack"      ),  Some (icon_fn (|i| &i.min_back  )),  None),
                Diff         => cell (c, label ("Diff"         ),  Some (icon_fn (|i| &i.diff      )),  None),
                PageDark     => cell (c, label ("Page Dark"    ),  Some (icon_fn (|i| &i.darken_pg )),  None),
                ImageDark    => cell (c, label ("Image Dark"   ),  Some (icon_fn (|i| &i.darken_im )),  None),
                TvYToggle    => cell (c, Some (Label::new ("%").sz (18)),  None,  None),
            } )
        ) .collect()
    };



    // now we can now start constructing our various dyanmic grid variants

    // first a helper to pick out the right cell from its id
    let c = |c: Cell_T| -> Arc <ActionCell> {
        cells .get(&c) .map (|cell| cell.clone()) .expect ("grid requested a cell not even constructed!")
    };

    // for default grid positioning, we'll start just a bit towards the top-right corner
    let start_pos = Point { x: 3840-450, y: 250 };
    let default_pos = Arc::new ( PointAtomic::new (start_pos) );

    // helper for grid construction
    let build_action_grid = |label: &str, grid: Vec<Vec<Arc<ActionCell>>>, cur_pos: Arc<PointAtomic>| {
        let visible = conf .read_conf__qbar_grid_visible (label) .unwrap_or (true);
        let cur_pos = conf .read_conf__qbar_grid_pos (label) .map (|p| Arc::new (PointAtomic::new (p))) .unwrap_or (cur_pos);
        Arc::new ( ActionGrid {
            label      : label.into(),
            cell_sz    : CellDims::new (38,22),
            grid_sz    : GridDims::new (3,3),
            is_visible : Flag::new (visible),
            is_persist : Flag::new (visible),
            grid, cur_pos,
            ..ActionGrid::default()
        } )
    };

    // general use grid
    let base = build_action_grid ( "base",
        vec! (
            vec! ( c(Switche),   c(SwitcheBlind),  c(Brightness) ),
            vec! ( c(TabsBlind), c(Tabs),          c(Media)      ),
            vec! ( c(Arrows),    c(Empty),         c(MinBack)    ),
        ),
        default_pos.clone()
    );

    // ide specific
    let ide = build_action_grid ( "ide",
        vec! (
            vec! ( c(Switche),   c(SwitcheBlind),  c(Brightness) ),
            vec! ( c(TabsBlind), c(Tabs),          c(Media)      ),
            vec! ( c(Arrows),    c(Diff),          c(MinBack)    ),
        ),
        // ^^ we'll set IDE qbar-grid positioning to be remembered separately
        Arc::new ( PointAtomic::new (start_pos) )
    );

    // browser specific
    let web = build_action_grid ( "web",
        vec! (
            vec! ( c(Switche),    c(SwitcheBlind),  c(Brightness) ),
            vec! ( c(TabsBlind),  c(Refresh),       c(Media)      ),
            vec! ( c(PageDark),   c(ImageDark),     c(MinBack)    ),
        ),
        default_pos.clone()
    );

    // TradingView
    let trading_view = build_action_grid ( "TradingView",
        vec! (
            vec! ( c(Switche),   c(SwitcheBlind),  c(Brightness) ),
            vec! ( c(TabsBlind), c(TvYToggle),     c(Media)      ),
            vec! ( c(PageDark),  c(ImageDark),     c(MinBack)    ),
        ),
        Arc::new ( PointAtomic::new ( Point { x: 2500, y: 4 } ) )
    );


    // finally we can build the runtime get-grid fn itself
    let wel = WinEventsListener::instance();
    //
    let last_grid = Mutex::new(base.clone());
    // ^^ we'll maintain a 'cur-grid' so we can impl 'ignore' aka keep cur grid for some fgnds like switche
    //
    let get_grid_fn : GetGridFn = Box::new ( move || {
        use ExeGroups::*;

        let fi = wel .fgnd_info .read().unwrap();

        // Lets filter out common windows classes .. menus, dialogs, task-switcher, icon-titles
        // .. ^^ naah its pointless for now .. but we'll keep it commented in case comes in handy later
        //if let Some (g) = match fi.class.as_str() {
        //    //"#32768" | "#32770" | "#32771" | "#32772" => Some (disabled),
        //    _ => None,
        //} { return g };

        // next we'll check exe groups
        let exe_grp = ExeGroups::check (fi.exe.as_str());

        // but first lets cover cases that need title lookup
        if exe_grp == Browser && fi.title.contains("TradingView") {
            *last_grid.lock().unwrap() = trading_view.clone();
            return trading_view.clone()
        }

        // and finally the generic exe based groups
        // Note that for cases we want to make no changes to grid (e.g. switche or gamgee), we'll return the currently active grid itself
        // .. for Switche, we want to avoid its auto-hide from triggering due to qbar fgnd changes
        // .. for gamgee, the btnd wont work well (esp the hide btn) if last fgnd has qbar on, but general qbar is off .. oh well
        let mut lg = last_grid .lock().unwrap();
        let next_grid = match ExeGroups::check (fi.exe.as_str()) {
            Switche | Gamgee | Dusky | Krusty => &*lg,
            Browser => &web,
            IDE     => &ide,
            _       => &base,
        }.clone();
        *lg = next_grid.clone();
        next_grid

    } );

    //  and finally we can register that with qbar .. (which will query it at runtime for dynamic grid provisioning)
    k.qbar.register_get_grid_fn (get_grid_fn);

}






// Chrome-Shortkeys two-stroke-combo gen helper .. (not krusty two-stroke) .. similar to that for for IDE, its very restrictive as we'd want
// .. the second (unsuppressed) stroke to not trigger anything either .. plus, for shortkeys, can only use till f19 ..
// so we'll use .. alt-ctrl-F13-F15 as first strokes, and alt-F13-F19 as second strokes .. (7*3=21)
//
// note that to make these chrome shortcuts work .. first installed shortkeys extension ..
// .. then there, set the hotkeys as below, and set them to exec javascript copied directly from bookmarklets (page/im darkening etc)
// .. (directly trying to trigger the bookmarklets didnt work .. oh well)
//
fn shortkeys_two_stroke_combo (s1k:Key, s2k:Key) -> AF {
    let s1c = ag().k(s1k).m(alt).m(ctrl).gen_af();
    let s2c = ag().k(s2k).m(alt).gen_af();
    Arc::new ( move || { s1c(); s2c(); } )
}





/// __** Volume, Mute, .. w/Caps Tracks Play, Pause, Next, Prev, .. w/Shift Skip Fwd/Bkwd **__
fn setup_combos__media (media: QbarCellId, k:KR) {
    let ks = k.ks;

    // mouse click can do volume up/down, or play-pause (with caps/shift)
    k.cm .add_combo ( cg().qc(media).ev(Press),           ag().k(VolumeMute) );                     // volume mute
    k.cm .add_combo ( cg().qc(media).ev(Press).m(caps),   ag().k(VolumeUp).m(lctrl).m(lshift) );    // play-pause
    k.cm .add_combo ( cg().qc(media).ev(Press).m(shift),  ag().k(VolumeUp).m(lctrl).m(lshift) );    // play-pause

    // right click can do media next, or with caps/shift can do media prev
    k.cm .add_combo ( cg().qc(media).ev(RbtnPress),           ag().af(media_next_action (ks,  true)) );  // next-track
    k.cm .add_combo ( cg().qc(media).ev(RbtnPress).m(caps),   ag().af(media_next_action (ks, false)) );  // prev-track
    k.cm .add_combo ( cg().qc(media).ev(RbtnPress).m(shift),  ag().af(media_next_action (ks, false)) );  // prev-track

    // for use w/ rbtn-pressed invocation, at least for next track, we'll overload just on click too
    k.cm .add_combo ( cg().qc(media).ev(Press).m(caps).m(shift),   ag().af(media_next_action (ks, true)) );  // next-track
    // (note that this lines up with caps-shift-wheel below for next/prev track)

    // middle click disables the audio mem-guard
    let amg = mem_guard::AudioMemGuard::instance();
    k.cm .add_combo ( cg().qc(media).ev(MbtnClick),   ag().af (Arc::new (|| amg.disable())) );

    // wheels can do volume up/down
    k.cm .add_combo ( cg().qc(media).ev(WheelBkwd),   ag().k(VolumeDown) );   // volume-down
    k.cm .add_combo ( cg().qc(media).ev(WheelFrwd),   ag().k(VolumeUp  ) );   // volume-up

    // caps-wheel should have a carve-out for caps-rbtn-scroll (coz the invocation could be on rbtn held)
    k.cm .add_combo ( cg().qc(media).ev(WheelFrwd).m(caps),   ag().af(no_action()) );

    // shift-wheel can do media skip-fwd/bkwd  (again, equi sends shift wheels as h-wheel)
    k.cm .add_combo ( cg().qc(media).ev(HWheelBkwd).m(lshift),   ag().af (media_skips_action (1, ks,  true)) );  // skip-fwd
    k.cm .add_combo ( cg().qc(media).ev(HWheelFrwd).m(lshift),   ag().af (media_skips_action (1, ks, false)) );  // skip-bkwd

    // caps-shift-wheel can do media next/prev  (egui sends shift wheels as h-wheel)
    k.cm .add_combo ( cg().qc(media).ev(HWheelBkwd).m(caps).m(lshift),   ag().af (media_next_action (ks,  true)) );  // next-track
    k.cm .add_combo ( cg().qc(media).ev(HWheelFrwd).m(caps).m(lshift),   ag().af (media_next_action (ks, false)) );  // prev-track


    // hover sets the flag that the render-time icon_fn checks for its caps/shift icon switching
    k.cm .add_combo ( cg().qc(media).ev(HoverStart).wcma(),  ag().af (Arc::new (|| MEDIA_HOVERED.set()  )) );
    k.cm .add_combo ( cg().qc(media).ev(HoverEnd  ).wcma(),  ag().af (Arc::new (|| MEDIA_HOVERED.clear())) );
}




/// __** Switche Task Switching **__
fn setup_combos__switche (switche: QbarCellId, k:KR) {
    let ks = k.ks;

    let sw_wh_af = Arc::new ( move || {
        // this is a lil funky, because we want to get into alt-tab and clear out fsc (which will hide qbar) ..
        // then upon rbtn release, alt will be ensured-inactive, and that will activate sw selection like it should!
        // But in qbar persistent mode, we dont want it armed, so we'll immediately disarm it
        // (Note that sending shift-tabs wont work here coz switche hook checks for physical shift down)

        // we'll want a guard against re-entrancy as wheel spin can be fast, and our invocation scheme needs delays
        static stamp: LazyLock<Mutex<Instant>> = LazyLock::new (|| Mutex::new (Instant::now()));
        if let Ok (mut t_last) = stamp.lock()  &&  t_last.elapsed().as_millis() > 200 {
            *t_last = Instant::now();
        } else { return }

        thread::spawn ( move || {
            // ^^ we'll need delays so we spawn out
            ks.clear_cur_sticky_fsc();
            // ^^ this will also do a hide if we were in fsc (ie. not persistent)
            thread::sleep (Duration::from_millis(100));
            // ^^ this delay helps avoid the fgnd changes from qb hide while switche is coming up switche
            ks.mod_keys.lalt.ensure_active();
            Tab.press_release();
            if ks.mouse.rbtn.down.is_set() {
                ks.in_right_btn_scroll_state.set();
                // ^^ this will prime the rbtn release to activate selection
            } else {
                // and if in persistent mode (rbtn not held), we want to disarm and release Alt)
                thread::sleep (Duration::from_millis(100));
                // ^^ let switche hear the alt-tab and its popup come up armed
                Space.press_release();
                ks.mod_keys.lalt.ensure_inactive();
            }
        } );
    } );

    // lets also kick it once to get the lazy cached Instant fill up (else it would ignore first call)
    sw_wh_af();

    k.cm .add_combo ( cg().qc(switche).ev(WheelBkwd).wcm(lalt),  ag().af (sw_wh_af.clone()) );   // invoke switche
    k.cm .add_combo ( cg().qc(switche).ev(WheelFrwd).wcm(lalt),  ag().af (sw_wh_af.clone()) );   // invoke switche
    // ^^ the lalt wc is simply cause we do some lalt mucking about inside the AF for this

    let sw_release = {
        // scrolls here bring up switche, so a click can do sw selection activation .. (no click-to-close as thad be confusing)
        // (^^ we're putting this on release (cf click) coz clicks come out at release anyway, except if held too long, theres nothing)
        let select = ag().k(Space).m(lctrl).mkg_nw().gen_af();    // again ctrl-alt-space is the most harmless (cf Enter)
        Arc::new ( move || {
            if k.wel.fg_eval (check_switche_fgnd) {
                if ks.mod_keys.lalt.active.is_set() {       // if Alt is active we're prob still in qbar sw cell
                    select();                               // so first disarm
                    ks.mod_keys.lalt.ensure_inactive();     // then release Alt
                }
                select();    // and this one to actually activate the selection
            }
            // (could have sent Enter etc too, but those have more consequences if they land on other windows)
        } )
    };
    k.cm .add_combo ( cg().qc(switche).ev(Release).wcm(lalt),  ag().af(sw_release) );
}




/// _** Direct Task Switching (switche-blind) **__
fn setup_combos__switche_blind (switche_blind: QbarCellId, k:KR) {
    // blind switch is just sending prev/next, but we gotta refresh the snapshot before we start
    // we're going to track whether we've refreshed, and have it clear whenever cursor leaves the cell
    // .. but the switching can trigger grid layout change, which can end/restart hover
    // .. so instead we'll only clear refresh flag if we're hovered out for a bit

    static _refreshed : LazyLock<Flag> = LazyLock::new (Flag::default);
    let refreshed = &_refreshed;   // &'static that can be moved to threads without cloning
    static _refr_clr_armed : LazyLock<Flag> = LazyLock::new (Flag::default);
    let refr_clr_armed = &_refr_clr_armed;

    let hov_start = Arc::new ( move || {
        refr_clr_armed.clear();
        k.qbar .set_freeze_grid (true);
    } );
    let hov_end = Arc::new ( move || {
        refr_clr_armed.set();
        k.qbar .set_freeze_grid (false);
        thread::spawn ( move || {
            thread::sleep (Duration::from_millis(100));
            if refr_clr_armed.is_set() { refr_clr_armed.clear(); refreshed.clear(); }
        } );
    } );
    k.cm .add_combo ( cg().qc(switche_blind).ev(HoverStart),  ag().af(hov_start) );  // clear snap refresh flag
    k.cm .add_combo ( cg().qc(switche_blind).ev(HoverEnd  ),  ag().af(hov_end  ) );  // clear snap refresh flag if done

    // now the actual nav-fn-gen
    let nav_af = move |is_bkwd| {
        use SwitchePipeCmd::*;
        let refresh = SnapListRefresh.send_af();
        let nav = if is_bkwd { SnapListSwitchNext.send_af() } else { SnapListSwitchPrev.send_af() };
        Arc::new ( move || {
            if refreshed.is_set() { nav() }
            else { // we'll have to refresh, and give some time for the win-enum snap to be taken
                let (refresh, nav) = (refresh.clone(), nav.clone());
                thread::spawn ( move || {
                    refresh(); refreshed.set();
                    thread::sleep (Duration::from_millis(15));
                    // ^^ switche needs time to process the refresh hotkey and take the win-enum snap
                    nav();
            } ); }
        } )
    };
    k.cm .add_combo ( cg().qc(switche_blind).ev(WheelBkwd),  ag().af (nav_af (true )) );   // next window
    k.cm .add_combo ( cg().qc(switche_blind).ev(WheelFrwd),  ag().af (nav_af (false)) );   // prev window

    // for lbtn-press, we want it to switch to last-active window, but also have snapshot refreshed
    let lbtn_af = nav_af (true);
    let lbtn_af = Arc::new (move || {
        refreshed.clear(); lbtn_af();
        // we'll also want to clear things up for any wheel scrolls that follow
        // and do that past the delay from actual nav, and from hov-end-restart (from fgnd change)
        thread::spawn (move || { thread::sleep (Duration::from_millis(150)); refreshed.clear(); } );
    });
    k.cm .add_combo ( cg().qc(switche_blind).ev(Press),  ag().af(lbtn_af) );   // last window

    // rbtn/mbtn close the current window
    k.cm .add_combo ( cg().qc(switche_blind).ev(RbtnPress),  ag().k(F4).m(lalt) );  // close window
    k.cm .add_combo ( cg().qc(switche_blind).ev(MbtnPress),  ag().k(F4).m(lalt) );  // close window
}




/// _** Ctrl-Tab switching **__
fn setup_combos__tabs (tabs: QbarCellId, k:KR) {
    let ks = k.ks;

    fn tabs_wh_af (ks:KSR, dir_bkwd:bool) -> AF {
        Arc::new ( move || {
            ks.mod_keys.lctrl.ensure_active();
            if dir_bkwd { Tab.press_release() }
            else { LShift.press(); Tab.press_release(); LShift.release(); }
        } )
    }
    k.cm .add_combo ( cg().qc(tabs).ev(WheelBkwd).wcma(),  ag().af (tabs_wh_af (ks, true )) );   // ctrl-tab
    k.cm .add_combo ( cg().qc(tabs).ev(WheelFrwd).wcma(),  ag().af (tabs_wh_af (ks, false)) );   // ctrl-shift-tab

    let tabs_hover_end_af = Arc::new ( move || {
        ks.mod_keys.lctrl.ensure_inactive();
    } );
    k.cm .add_combo ( cg().qc(tabs).ev(HoverEnd).wcma(),  ag().af(tabs_hover_end_af) );   // ensure ctrl inactive

    let tabs_release = {
        // again like for switche above, we'll put on release
        // and if ctrl-active, we'll just release ctrl to have any ctrl-tabs activate
        // Sadly, unlike for sw, there's no way to disarm things like ide switcher (so they escape on fgnd change)
        // .. as such, actually just doing hover-out of the cell is more robust in most apps
        Arc::new ( move || {
            ks.mod_keys.lctrl.ensure_inactive();
            // ^^ and here too, we disabled close-on-click coz its too easy to mix-up
        } )
    };
    k.cm .add_combo ( cg().qc(tabs).ev(Release).wcma(),  ag().af(tabs_release) );   // end ctrl-tab
}




/// _** Direct Tabs Switching **__
fn setup_combos__tabs_blind (tabs_blind: QbarCellId, k:KR) {
    k.cm .add_combo ( cg().qc(tabs_blind).ev(WheelBkwd),  ag().k(PageDown).m(ctrl) );   // next tab
    k.cm .add_combo ( cg().qc(tabs_blind).ev(WheelFrwd),  ag().k(PageUp  ).m(ctrl) );   // prev tab
    k.cm .add_combo ( cg().qc(tabs_blind).ev(Press    ),  ag().k(Tab).m(ctrl)      );   // last tab
    k.cm .add_combo ( cg().qc(tabs_blind).ev(RbtnPress),  ag().k(W).m(lctrl)       );   // close tab
    k.cm .add_combo ( cg().qc(tabs_blind).ev(MbtnPress),  ag().k(W).m(lctrl)       );   // close tab
}




/// _** Brightness .. plus .. dusky, gamma, gamgee overloads !! **__
fn setup_combos__brightness (brightness: QbarCellId, k:KR) {

    fn gen_br_incr_af (incr:i32) -> AF {
        Arc::new ( move || { let _ = incr_brightness (2 * incr); } )
    }
    let br_incr_neg = ag().af(gen_br_incr_af(-1));
    let br_incr_pos = ag().af(gen_br_incr_af( 1));

    let dusky_gamma_next = ag().k(Period).m(shift).m(win);
    let dusky_gamma_prev = ag().k(Comma ).m(shift).m(win);
    let dusky_eff_next   = ag().k(Period).m(alt  ).m(win);
    let dusky_eff_prev   = ag().k(Comma ).m(alt  ).m(win);
    //let af_dusky_mag_next   = ag().k(Period).m(ctrl ).m(win);
    //let af_dusky_mag_prev   = ag().k(Comma ).m(ctrl ).m(win);

    // wheel alone can adjust brightness
    k.cm .add_combo ( cg().qc(brightness).ev(WheelBkwd),             br_incr_neg.clone() );
    k.cm .add_combo ( cg().qc(brightness).ev(WheelFrwd),             br_incr_pos.clone() );

    // shift wheel can cycle dusky gamma
    k.cm .add_combo ( cg().qc(brightness).ev(HWheelBkwd).m(shift),   dusky_gamma_next.clone() );
    k.cm .add_combo ( cg().qc(brightness).ev(HWheelFrwd).m(shift),   dusky_gamma_prev.clone() );

    // caps-wheel can cycle dusky effects
    k.cm .add_combo ( cg().qc(brightness).ev(WheelBkwd).m(caps),     dusky_eff_next.clone() );
    k.cm .add_combo ( cg().qc(brightness).ev(WheelFrwd).m(caps),     dusky_eff_prev.clone() );

    // note that caps-alt-wheel is directly set up to do krusty dimming overlay opacity adjustment
    // note also caps-win-wheel is handled directly by krusty for dusky-zoom .. (similar to alt-wheel for brightneess)
    // ..further lshift-win-wheel is now directly gamma preset cycling too .. but we'll let the above stand too, meh


    let fgnd_allowing_af = |af:AF| { Arc::new (move || { win_allow_fgnd_all(); af(); }) };
    // ^^ for hotkeys that toggle dusky's hwnd overlays, allowing fgnd steal on qbar can help overlays come to fgnd
    let dusky_gamma_reapply = fgnd_allowing_af (ag().k(I).m(shift).m(win).m(ctrl ).gen_af());
    let dusky_gamma_tog     = fgnd_allowing_af (ag().k(I).m(shift).m(win)         .gen_af());
    let dusky_mode_tog      = fgnd_allowing_af (ag().k(I).m(alt  ).m(win).m(shift).gen_af());
    let dusky_eff_tog       = fgnd_allowing_af (ag().k(I).m(alt  ).m(win)         .gen_af());

    // click alone repplies gamma, w/shift toggles gamma, w/caps toggles effect, w/caps+shift toggles fullscreen effect
    k.cm .add_combo ( cg().qc(brightness).ev(Click),                  ag().af(dusky_gamma_reapply) );
    k.cm .add_combo ( cg().qc(brightness).ev(Click).m(shift),         ag().af(dusky_gamma_tog) );
    k.cm .add_combo ( cg().qc(brightness).ev(Click).m(caps),          ag().af(dusky_eff_tog) );
    k.cm .add_combo ( cg().qc(brightness).ev(Click).m(caps).m(shift), ag().af(dusky_mode_tog) );


    let dimming_clearing_af = |af:AF| { Arc::new (move || { af(); k.overlay.clear_overlay(); }) };
    // ^^ we'll wrap dusky overlay/overide clearing AFs with clearing krusty dimming overlay too
    let clear_overlays  = dimming_clearing_af (ag().k(F12   ).m(alt).m(win).gen_af());
    let clear_overrides = dimming_clearing_af (ag().k(Insert).m(alt).m(win).gen_af());

    // rbtn-click can clear dusky overlays, and w/shift clears overrides too .. (both will also clear krusty dimming overlay)
    k.cm .add_combo ( cg().qc(brightness).ev(RbtnClick),             ag().af(clear_overlays) );
    k.cm .add_combo ( cg().qc(brightness).ev(RbtnClick).m(shift),    ag().af(clear_overrides) );

    // middle/side btn can bring up gamgee
    k.cm .add_combo ( cg().qc(brightness).ev(MbtnClick),    ag().af (Arc::new (bringup_gamgee)) );
}




/// _** Wheel to Arrows **__
fn setup_combos__arrows (arrows: QbarCellId, k:KR) {
    let arrow_up   =  ag().k(ExtUp  );
    let arrow_down =  ag().k(ExtDown);
    let line_up    =  ag().k(I      ).m(alt).m(ctrl);
    let line_down  =  ag().k(Comma  ).m(alt).m(ctrl);

    let nav_loc_back       =  ag().k(ExtLeft ).m(alt);
    let nav_loc_frwd       =  ag().k(ExtRight).m(alt);
    let nav_edit_loc_back  =  ag().k(ExtLeft ).m(alt).m(shift);
    let nav_edit_loc_frwd  =  ag().k(ExtRight).m(alt).m(shift);

    k.cm .add_combo ( cg().qc(arrows).ev(WheelBkwd),  arrow_down );
    k.cm .add_combo ( cg().qc(arrows).ev(WheelFrwd),  arrow_up   );

    k.cm .add_combo ( cg().qc(arrows).ev(WheelBkwd).m(caps),  line_down );
    k.cm .add_combo ( cg().qc(arrows).ev(WheelFrwd).m(caps),  line_up   );

    k.cm .add_combo ( cg().qc(arrows).ev(HWheelBkwd).m(lshift),  nav_loc_frwd );
    k.cm .add_combo ( cg().qc(arrows).ev(HWheelFrwd).m(lshift),  nav_loc_back );

    k.cm .add_combo ( cg().qc(arrows).ev(HWheelBkwd).m(caps).m(lshift),  nav_edit_loc_frwd );
    k.cm .add_combo ( cg().qc(arrows).ev(HWheelFrwd).m(caps).m(lshift),  nav_edit_loc_back );
}




/// _** Refresh for browser etc **__
fn setup_combos__refresh (refresh: QbarCellId, k:KR) {
    // cell mouse click can do page refresh
    k.cm .add_combo ( cg().qc(refresh).ev(Press),  ag().k(F5) );

    let nav_bkwd = ag().k(ExtLeft ).m(lalt).gen_af();
    let nav_fwd  = ag().k(ExtRight).m(lalt).gen_af();

    let zoom_in  = ag().k(Equal).m(lctrl).gen_af();
    let zoom_out = ag().k(Minus).m(lctrl).gen_af();

    // mouse wheel can do zoom in/out
    k.cm .add_combo ( cg().qc(refresh).ev(WheelBkwd),  ag().af(zoom_out) );
    k.cm .add_combo ( cg().qc(refresh).ev(WheelFrwd),  ag().af(zoom_in ) );

    // shift-wheel can do nav back/forward
    k.cm .add_combo ( cg().qc(refresh).ev(HWheelBkwd).m(lshift),  ag().af(nav_bkwd) );
    k.cm .add_combo ( cg().qc(refresh).ev(HWheelFrwd).m(lshift),  ag().af(nav_fwd ) );

    // rbtn-press can do reader-view (alt-shift-R via chrome) .. (but we could also do alt-shift-1 for the reader-mode bookmarklet)
    k.cm .add_combo ( cg().qc(refresh).ev(RbtnPress),  ag().k(R).m(alt).m(shift) );
}




/// _** Minimize and window Send-to-Back (RBtn) .. plus .. LBtn Qbar drag, MBtn Qbar close **__
fn setup_combos__min_back (min_back: QbarCellId, k:KR) {

    // overloaded on this cell, we want it such that upon invoc-at-cursor if we release in this square,
    // .. then we'd hide the qbar instead of the default of making it go back to persisted state/pos (and vice-versa)
    // but rbtn-rel is handled by kr itself, so we wont hear it here .. so we'll just set/clear flag on hover-in/out

    let af_min_back = Arc::new (move || {
        if let Ok(fgi) = k.wel.fgnd_info.read() {
            win_min_and_back(fgi.hwnd)
        }
    } );

    static _pers_flag_cache : LazyLock<Flag> = LazyLock::new (Flag::default);
    let pers_flag_cache = &_pers_flag_cache;
    let af_hov_start = Arc::new (move || {
        if k.ks.mouse.rbtn.down.is_set() {
            let prior_persist = k.qbar.cur_grid_check_prior_persist();
            pers_flag_cache.store (prior_persist);                 // cache prior flag state
            k.qbar.cur_grid_set_prior_persist (!prior_persist);    // toggle actual flag
        }
    } );

    let af_hov_end = Arc::new (move || {
        // wanna restore flag from cache .. but only if qb is still visible .. (since qb-hide also gives hov-end)
        if k.qbar.cur_grid_check_visible() {
            k.qbar.cur_grid_set_prior_persist (pers_flag_cache.is_set())
        }
    } );

    let qbar_drag = Arc::new ( move || {
        // for drag, we just set a flag and let krusty handle it (incl clearing flag on lbtn release)
        k.qbar.set_dragging(true);
        // we'll also make it not do snap
        k.ks.no_snap.store(k.qbar.hwnd());
        // plus we'll also make lbtn click make qbar persist
        k.qbar.set_persistent();
        // and give some viz feedback of change .. (wont close qb coz we've set persist flag)
        k.ks.clear_cur_sticky_fsc();
    });

    //let exit_drag = Arc::new ( move || k.qbar.set_dragging(false));
    // we'll explicitly not set it here and rely on global release, just to face potential issues sooner

    let qbar_close = Arc::new ( move ||  k.qbar.hide(true) );

    k.cm .add_combo ( cg().qc(min_back).ev(Press     ),  ag().af (qbar_drag   ) );    // l-click  ->  persist-qbar, enable drag
    k.cm .add_combo ( cg().qc(min_back).ev(RbtnClick ),  ag().af (af_min_back ) );    // r-click  ->  min-and-back (for active hwnd)
    k.cm .add_combo ( cg().qc(min_back).ev(MbtnClick ),  ag().af (qbar_close  ) );    // m-click  ->  close-qbar
    k.cm .add_combo ( cg().qc(min_back).ev(HoverStart),  ag().af (af_hov_start) );    // hover    ->  mark to hide upon rbtn-rel
    k.cm .add_combo ( cg().qc(min_back).ev(HoverEnd  ),  ag().af (af_hov_end  ) );    // un-hover ->  un-mark hide upon rbtn-rel
}




/// _** Diff Nav (while IDE fgnd) **__
fn setup_combos__diff (diff: QbarCellId, k:KR) {
    k.cm .add_combo ( cg().qc(diff).ev(WheelBkwd),    ag().k(ExtDown ).m(ctrl).m(alt) );    // next diff
    k.cm .add_combo ( cg().qc(diff).ev(WheelFrwd),    ag().k(ExtUp   ).m(ctrl).m(alt) );    // prev diff
    k.cm .add_combo ( cg().qc(diff).ev(Press    ),    ag().k(ExtRight).m(ctrl).m(alt) );    // accept left  -> right
    k.cm .add_combo ( cg().qc(diff).ev(RbtnPress),    ag().k(ExtLeft ).m(ctrl).m(alt) );    // accept right -> left
}




/// __** Darkening / brightening for Web Pages **__
fn setup_combos__page_dark (page_dark: QbarCellId, k:KR) {
    let darken      = shortkeys_two_stroke_combo (F13, F13);
    let lighten     = shortkeys_two_stroke_combo (F13, F14);
    let dark_mode   = shortkeys_two_stroke_combo (F13, F17);
    let invert_mode = shortkeys_two_stroke_combo (F13, F18);
    let inv_darken  = shortkeys_two_stroke_combo (F14, F14);
    let inv_lighten = shortkeys_two_stroke_combo (F14, F15);
    let zap_all     = shortkeys_two_stroke_combo (F14, F16);

    k.cm .add_combo ( cg().qc(page_dark).ev(WheelBkwd),          ag().af(darken    ) );
    k.cm .add_combo ( cg().qc(page_dark).ev(WheelBkwd).m(caps),  ag().af(inv_darken) );

    k.cm .add_combo ( cg().qc(page_dark).ev(WheelFrwd),          ag().af(lighten    ) );
    k.cm .add_combo ( cg().qc(page_dark).ev(WheelFrwd).m(caps),  ag().af(inv_lighten) );

    k.cm .add_combo ( cg().qc(page_dark).ev(Release  ),          ag().af(invert_mode ) );

    k.cm .add_combo ( cg().qc(page_dark).ev(RbtnPress),          ag().af(dark_mode   ) );
    k.cm .add_combo ( cg().qc(page_dark).ev(MbtnPress),          ag().af(zap_all     ) );
}




/// __** Darkening / brightening for Images only **__
fn setup_combos__image_dark (image_dark: QbarCellId, k:KR) {
    let im_darken   = || shortkeys_two_stroke_combo (F13, F15);
    let im_brighten = || shortkeys_two_stroke_combo (F13, F16);
    let im_zap      = || shortkeys_two_stroke_combo (F13, F19);
    let im_inv      = || shortkeys_two_stroke_combo (F14, F13);

    k.cm .add_combo ( cg().qc(image_dark).ev(WheelBkwd),  ag().af(im_darken()  ) );
    k.cm .add_combo ( cg().qc(image_dark).ev(WheelFrwd),  ag().af(im_brighten()) );

    k.cm .add_combo ( cg().qc(image_dark).ev(Press),          ag().af(im_inv()) );
    k.cm .add_combo ( cg().qc(image_dark).ev(Press).m(caps),  ag().af(im_zap()) );
    k.cm .add_combo ( cg().qc(image_dark).ev(RbtnPress),      ag().af(im_zap()) );
}




/// __** y-axis percent toggle for TradingView **__
fn setup_combos__tv_y_toggle (tv_y_toggle: QbarCellId, k:KR) {
    k.cm .add_combo ( cg().qc(tv_y_toggle).ev(WheelBkwd),  ag().k(P).m(lalt) );
    k.cm .add_combo ( cg().qc(tv_y_toggle).ev(WheelFrwd),  ag().k(P).m(lalt) );
    k.cm .add_combo ( cg().qc(tv_y_toggle).ev(Press    ),  ag().k(P).m(lalt) );
}





