#![allow (non_snake_case)]


use std::thread;
use std::sync::{OnceLock, RwLock};
use std::sync::mpsc::{channel, Sender};
use std::sync::atomic::{AtomicIsize, Ordering};
use windows::core::BOOL;
use windows::Win32::Foundation::{HWND};
use windows::Win32::UI::Accessibility::{HWINEVENTHOOK, SetWinEventHook};
use windows::Win32::UI::WindowsAndMessaging::{GetMessageW, MSG, EVENT_SYSTEM_FOREGROUND, EVENT_SYSTEM_MINIMIZEEND, EVENT_OBJECT_NAMECHANGE};



use crate::*;


enum WinEvent {
    Foreground (Hwnd),
    TitleChanged (Hwnd),
}


#[derive (Debug, Default, Clone)]
pub struct FgndInfo {
    pub hwnd  : Hwnd,
    pub pid   : u32,
    pub exe   : String,
    pub title : String,
    pub class : String,
}


pub struct WinEventsListener {

    pub is_hooked : Flag,
    pub fgnd_info : RwLock <FgndInfo>,

    // we'll hold a hwnd ref for q-bar window to discount during fgnd tracking
    self_hwnd : AtomicIsize,

    // just a local queue for processing hook event before injecting into main input-processor event queue
    work_queue : Sender <WinEvent>,

    // and we'll grab an InputProcessor ref during init (to pump fgnd events through)
    iproc : &'static InputProcessor,

}


impl WinEventsListener {

    pub fn instance () -> &'static WinEventsListener {
        static INSTANCE: OnceLock <&'static WinEventsListener> = OnceLock::new();

        *INSTANCE .get_or_init ( || {

            let (win_evs_sender, win_evs_receiver) = channel();

            let wel: &'static WinEventsListener = Box::leak (Box::new (WinEventsListener {
                is_hooked  : Flag::default(),
                fgnd_info  : RwLock::new ( FgndInfo::default() ),
                self_hwnd  : AtomicIsize::default(),
                work_queue : win_evs_sender,
                iproc      : InputProcessor::instance(),
            } ) );

            // now lets start our local worker thread
            thread::spawn (move || {
                while let Ok(event) = win_evs_receiver.recv() {
                    wel.process_win_event(event)
                }
            } );

            // in theory, we could setup-hooks here before returning, but we'll instead let user-code do that, e.g. based on configs
            wel
        } )
    }


    pub fn setup_win_event_hooks (&'static self) {
        /* Reference:
            pub unsafe fn SetWinEventHook (
                eventmin: u32, eventmax: u32, cb_dll: HINSTANCE, cb: WINEVENTPROC,
                idprocess: u32, idthread: u32, dwflags: u32
            ) -> HWINEVENTHOOK

            0x03   : EVENT_SYSTEM_FOREGROUND
            0x17   : EVENT_SYSTEM_MINIMIZEEND
            // ^^ we listen to un-minimize coz on clicks on taskbar win-os can un-minimize window w/o firing fgnd event !!

            0x800C : EVENT_OBJECT_NAMECHANGE        // e.g. when a window title changes
         */

        // if we already got setup once, we dont need to do it again
        if self.is_hooked.is_clear() { self.is_hooked.set(); } else { return }

        // before we start listening to events, lets update the fgnd_info with the current fgnd window
        self.enqueue_win_event (WinEvent::Foreground (utils::win_get_fgnd()));

        tracing::info! ("Starting Windows Events Listener..");

        thread::spawn ( move || unsafe {
            SetWinEventHook ( 0x0003, 0x0003, None, Some(Self::win_event_hook_cb), 0, 0, 0);
            SetWinEventHook ( 0x0017, 0x0017, None, Some(Self::win_event_hook_cb), 0, 0, 0);
            SetWinEventHook ( 0x800C, 0x800C, None, Some(Self::win_event_hook_cb), 0, 0, 0);

            // win32 only sends hook events to a thread with a 'message loop', so we'll  start a forever-loop waiting on GetMessage
            let mut msg: MSG = MSG::default();
            while BOOL(0) != GetMessageW (&mut msg, None, 0, 0) { };
        } );
    }


    pub unsafe extern "system" fn win_event_hook_cb (
        _id_hook: HWINEVENTHOOK, event: u32, hwnd: HWND,
        id_object: i32, id_child: i32, _id_thread: u32, _event_time: u32
    ) {
        if id_object == 0 && id_child == 0 {    // i.e its a parent window
            //let t = std::time::UNIX_EPOCH.elapsed().unwrap().as_millis();
            //tracing::debug!("--> {:16} : hook event: 0x{:X}, hwnd:{:?}, id_object: 0x{:4X}", t, event, hwnd, id_object);
            match event {
                EVENT_SYSTEM_FOREGROUND   =>  WinEventsListener::instance().enqueue_win_event ( WinEvent::Foreground (hwnd.into())   ),
                EVENT_SYSTEM_MINIMIZEEND  =>  WinEventsListener::instance().enqueue_win_event ( WinEvent::Foreground (hwnd.into())   ),
                EVENT_OBJECT_NAMECHANGE   =>  WinEventsListener::instance().enqueue_win_event ( WinEvent::TitleChanged (hwnd.into()) ),
                _ => { }
            }
        }
    }

    fn _stamp (&self) -> u128 {
        std::time::SystemTime::UNIX_EPOCH.elapsed().unwrap().as_millis()
    }

    fn enqueue_win_event (&self, event: WinEvent) {
        let _ = self.work_queue.send(event);
    }

    pub fn record_self_hwnd (&self, hwnd:Hwnd) {
        self.self_hwnd.store (hwnd.0, Ordering::Relaxed)
    }


    fn process_win_event (&self, event:WinEvent) {
        match event {
            WinEvent::Foreground (hwnd)   => self.update_fgnd_info (hwnd),
            WinEvent::TitleChanged (hwnd) => self.update_fgnd_info_title (hwnd),
        }
    }

    fn update_fgnd_info_title (&self, hwnd:Hwnd) {
        // we only care about title changes for the fgnd window being tracked!
        if ! self.fgnd_info.read() .is_ok_and (|fi| fi.hwnd == hwnd) {
            return
        }
        let title = utils::get_win_title(hwnd);
        let mut fi = self.fgnd_info.write().unwrap();
        if fi.hwnd == hwnd { fi.title = title; }
    }

    fn update_fgnd_info (&self, hwnd:Hwnd) {
        // we're going to filter out ourselves (if an hwnd has been stored for us)
        if hwnd == Hwnd (self.self_hwnd.load(Ordering::Relaxed)) {
            return
        }
        if !utils::check_window_visible(hwnd) {
            return
        }
        let pid   = utils::get_pid_by_hwnd(hwnd);
        let exe   = utils::get_exe_by_pid (pid) .unwrap_or("".into());
        let title = utils::get_win_title (hwnd);
        let class = utils::get_win_class_by_hwnd (hwnd);

        let info = FgndInfo { hwnd, pid, exe, title, class };
        //tracing::debug! ("fgnd: {:?}, exe: {:?}", hwnd, &fi_new.exe);

        // lets also exclude dusky overlays
        if info.class .contains ("WinDusky Overlay Host") { return }

        // lets first update our fgnd-info cache
        let hwnd = info.hwnd;
        *self.fgnd_info.write().unwrap() = info;

        // then push out an event for whoever wants to respond to it downstream
        self.iproc .inject_fgnd_event (hwnd);
    }


    pub fn fg_eval <FGFN> (&'static self, fgfn: FGFN) -> bool
        where FGFN : Fn (&FgndInfo) -> bool + Send + Sync + 'static
    {
        fgfn (&self.fgnd_info.read().unwrap())
    }


}
