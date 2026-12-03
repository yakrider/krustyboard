#![allow (non_snake_case, non_upper_case_globals)]


use std::sync::{RwLock, Mutex, LazyLock};
use std::{thread, time};

use rand::RngExt;
use rustc_hash::{FxHashMap, FxHashSet};
use windows::core::BOOL;
use windows::Win32::Foundation::{HWND, LPARAM, RECT};
use windows::Win32::UI::WindowsAndMessaging::{GetSystemMetrics, SM_CXMINTRACK, SM_CYMINTRACK, SW_RESTORE, SW_SHOWMAXIMIZED, WINDOWPLACEMENT};

use crate::{ *, utils::*};



#[derive (Debug, Default, Copy, Clone)]
pub struct Edge {xy:i32, tl:i32, br: i32}
// ^^ basically we're representing both vert and horiz edge sections .. if v, need {x, top, bottom}, if h need {y, l, r}


#[derive (Debug, Default, Copy, Clone)]
pub struct RectEdges { left:Edge, top:Edge, right:Edge, bottom:Edge }

#[derive (Debug, Copy, Clone)]
pub enum RectEdgeSide { Left, Top, Right, Bottom }


#[derive (Debug, Default, Clone)]
pub struct RectEdgeLists { vert:Vec<Edge>, horiz:Vec<Edge> }
impl RectEdgeLists {
    pub fn new_w_capacity (n:usize) -> RectEdgeLists {
        RectEdgeLists { vert: Vec::with_capacity(n), horiz:Vec::with_capacity(n) }
    }
}


#[derive (Debug, Default, Clone)]
pub struct WinSnapDat {
    pub hwnd          : Hwnd,
    pub rect          : RECT,
    pub padding       : RECT,
    pub win_placement : WINDOWPLACEMENT,
    pub workarea      : RECT,
    pub snap_thresh   : u32,
    pub pointer       : Point,
    pub edge_lists    : RectEdgeLists,
    pub win_grp       : Option<WinGroups_E>,
    pub grp_rects     : FxHashMap <Hwnd,RECT>,
}


#[derive (Debug, Default, Copy, Clone)]
struct Bounds { low:i32, high:i32 }
impl Bounds {
    #[allow (dead_code)]
    // The low and high bounds must be ordered for use in edge unification ..
    // .. however, the use of this is expected to be minimal as the ordering should be specified that way during creation
    // We'll leave it here both as a reminder, and for future reference/use
    pub fn ordered (&self) -> Bounds {
        if self.low <= self.high { *self } else { Bounds {low:self.high, high:self.low} }
    }
}


fn handle_pointer_window_drag (xt:i32, yt:i32, ks:KSR) {

    // we'll always try to drag/move to the cur pointer location .. (instead of when the pointer was when queued)
    // .. this makes things snappier and avoids the drag lag when queues start getting longer
    let Point {x, y} = get_pointer_loc();
    // and we'll short circuit if we're already there (esp at the end), but really it doesnt really matter either way
    if xt == x && yt == y { return }

    // we'll have saved mouse loc on win-lclick, so we can reference that on where/how to move the window
    let wsd = ks.win_snap_dat.read().unwrap();    // we'll hold this read-lock until this fn exits .. should be ok

    // if the dat had a wingroup, we only proceed if the hwnd matches the wingroup
    if let Some(wg) = wsd.win_grp
        && ! ks.win_groups .get_grp_hwnds(wg) .contains (&wsd.hwnd)
    { return }

    let (dx, dy) = ( x - wsd.pointer.x, y - wsd.pointer.y );
    let dest =  RECT {
        left   : wsd.rect.left   + dx,
        top    : wsd.rect.top    + dy,
        right  : wsd.rect.right  + dx,
        bottom : wsd.rect.bottom + dy,
    };
    let mut dr_snap = RECT::default();
    if !ks.mod_keys.lshift.down.is_set() && !ks.no_snap.contains(wsd.hwnd) {
        // if shift is down, we'll disable snap to allow finer drag/resize motions
        dr_snap = snap_to_edge_rect_delta (&dest, &wsd);
    }
    // we want to keep width/height same so we'll snap to left (and top) in preference to right (and bottom) if both of are available
    let dx_snap = if dr_snap.left != 0 { dr_snap.left} else { dr_snap.right };
    let dy_snap = if dr_snap.top  != 0 { dr_snap.top } else { dr_snap.bottom};
    win_move_to ( wsd.hwnd,
        dest.left + dx_snap,
        dest.top  + dy_snap,
        dest.right  - dest.left,
        dest.bottom - dest.top
    );
    if ks.mode_states.some_q1234_mode_active.is_set() { win_grp_move_mirrored (dx + dx_snap, dy + dy_snap, ks) }
}

fn win_grp_move_mirrored (dx:i32, dy:i32, ks:KSR) {
    let wsd = ks.win_snap_dat.read().unwrap();
    wsd.grp_rects .iter() .for_each (|(&hwnd,&rect)| {
        win_move_to (
            hwnd,
            rect.left + dx - wsd.padding.left,
            rect.top  + dy - wsd.padding.top,
            rect.right  - rect.left + wsd.padding.left + wsd.padding.right,
            rect.bottom - rect.top  + wsd.padding.top  + wsd.padding.bottom,
        );
    } )
}

fn re_position_maxed_window_for_drag (ks:KSR) {
    // for new loction for restored windows, we'll try and take proportions of pointer location relative to workarea
    // this will leave the new window always enclosing the pointer, and therefore ready for dragging
    let wsd = ks.win_snap_dat.read().unwrap();
    let (rect, wa) = (wsd.win_placement.rcNormalPosition, wsd.workarea);
    let (w, h)   = (rect.right - rect.left,  rect.bottom - rect.top);
    let (waw, wah) = (wa.right - wa.left,  wa.bottom - wa.top);

    let mut wp = wsd.win_placement;
    wp.rcNormalPosition.left =  wsd.pointer.x - wsd.pointer.x * w / waw;
    wp.rcNormalPosition.top =  wsd.pointer.y - wsd.pointer.y * h / wah;
    wp.rcNormalPosition.right = wp.rcNormalPosition.left + w;
    wp.rcNormalPosition.bottom = wp.rcNormalPosition.top + h;
    wp.showCmd = SW_RESTORE.0 as _;
    win_set_placement (wsd.hwnd, &mut wp);
}

fn ensure_maxed_windows_drag_ready (ks:KSR) -> bool {
    // it doesnt make sense to drag maximized windows as-is ..
    // - if we find a maximized window, we manually reposition it by the pointer in its original size first
    // - but it takes a bit for that to reflect in window-dimensions/edges etc that we want for drag/snap ..
    // - so we skip that round and set the hwnd to zero to indicate we need to re-capture next round

    if ks.win_snap_dat.read().unwrap().win_placement.showCmd == SW_SHOWMAXIMIZED.0 as u32 {
        re_position_maxed_window_for_drag (ks);
        // we'll zero out the hwnd so next time we'll refresh the snap-dat (so new dimensions/edges are reflected)
        ks.win_snap_dat.write().unwrap().hwnd = Hwnd(0);
        // and update the showCmd for when we get here hext mouse-move
        ks.win_snap_dat.write().unwrap().win_placement.showCmd = SW_RESTORE.0 as u32;
        return false
    }
    // now if the hwnd had been wiped, we'll re-capture snap-dat
    if ks.win_snap_dat.read().unwrap().hwnd == Hwnd(0) {
        let xy = get_pointer_loc();
        let hwnd = win_get_hwnd_from_point (xy);
        ks.capture_win_snap_dat (xy, hwnd, None);

    }
    true
}

pub fn handle_pointer_window_drag_spaced (x:i32, y:i32, ks:KSR) {
    // first, we gotta take care of any maximized windows before we attempt dragging/resizing them
    if !ensure_maxed_windows_drag_ready (ks) {
        return
    }
    // pointer move events stream much faster than reasonable to repaint for smooth perf .. so we'll redraw only for a fraction
    //if rand::thread_rng() .gen_range (0..10) < 7 { handle_pointer_window_drag (x, y, ks) }
    // ^^ no longer necessary since we've started dragging to cur pointer loc regardless of what was queued!
    handle_pointer_window_drag (x, y, ks);
}




fn handle_pointer_window_resize (x:i32, y:i32, ks:KSR) {
    let wsd = ks.win_snap_dat.read().unwrap();    // will hold read-lock until this fn exits
    let dest = RECT {
        left   : wsd.rect.left,
        top    : wsd.rect.top,
        right  : wsd.rect.right  + (x - wsd.pointer.x),
        bottom : wsd.rect.bottom + (y - wsd.pointer.y),
    };
    let mut dr = RECT::default();
    if !ks.mod_keys.lshift.down.is_set() && !ks.no_snap.contains(wsd.hwnd) {
        // if shift is down, we'll disable snap to allow finer drag/resize motions
        dr = snap_to_edge_rect_delta (&dest, &wsd);
    }
    win_move_to (
        wsd.hwnd,  dest.left,  dest.top,
        dest.right  - dest.left + dr.right,
        dest.bottom - dest.top  + dr.bottom
    );
}
pub fn handle_pointer_window_resize_spaced (x:i32, y:i32, ks:KSR) {
    // first, we gotta take care of any maximized windows before we attempt dragging/resizing them
    if !ensure_maxed_windows_drag_ready (ks) {
        return
    }
    // pointer move events stream much faster than reasonable to repaint for smooth perf ..
    // .. this is even more critical for resize as compared to drag, so we'll redraw for even smaller fraction of reports
    if rand::rng() .random_range (0..10) < 2 {
        handle_pointer_window_resize (x, y, ks)
    }
}




pub fn handle_pointer_action_cancel (ks:KSR) {
    let wsd = ks.win_snap_dat.read().unwrap();
    win_move_to (
        wsd.hwnd,  wsd.rect.left,  wsd.rect.top,
        wsd.rect.right - wsd.rect.left,
        wsd.rect.bottom - wsd.rect.top
    );
}




/// Find the nearest overlapping edge strictly within `(min_xy, max_xy)` or at `bound`,
/// returning the signed delta to align `win_edge` (adjusted by `pad_v`) with that edge.
fn snap_edge (win_edge:&Edge, pad_v:i32, edges:&[Edge], min_xy:i32, max_xy:i32, bound:Option<i32>) -> Option<i32> {
    edges.iter().fold (None, |best:Option<i32>, edge| {
        let in_range = (edge.xy > min_xy && edge.xy < max_xy) || bound == Some(edge.xy);
        if in_range && edge.br >= win_edge.tl && edge.tl <= win_edge.br {
            let delta = edge.xy - win_edge.xy - pad_v;
            if best.is_none_or (|b| delta.abs() < b.abs()) {
                return Some(delta);
            }
        }
        best
    } )
}


pub fn snap_closest_edge_side (ks:KSR, side_t:RectEdgeSide) {

    // helper to snap both leading and trailing edge in the desired direction within workarea-bounds, picking the smaller move
    fn snap_dir (lead:&Edge, pad_ld:i32, trail:&Edge, pad_trl:i32, edges:&[Edge], bound:i32, snap_fwd:bool) -> i32 {
        let frame_ld  = lead.xy  + pad_ld;
        let frame_trl = trail.xy + pad_trl;
        let (d_ld, d_trl) = if snap_fwd {
            let span = frame_ld - frame_trl;
            let d_ld  = snap_edge (lead,  pad_ld,  edges, frame_ld,  bound,        Some(bound));
            let d_trl = snap_edge (trail, pad_trl, edges, frame_trl, bound - span, None);
            (d_ld, d_trl)
        } else {
            let span = frame_trl - frame_ld;
            let d_ld  = snap_edge (lead,  pad_ld,  edges, bound,        frame_ld,  Some(bound));
            let d_trl = snap_edge (trail, pad_trl, edges, bound + span, frame_trl, None);
            (d_ld, d_trl)
        };
        match (d_ld, d_trl) {
            (Some(a), Some(b)) => if a.abs() <= b.abs() { a } else { b },
            (Some(a), None)    => a,
            (None,    Some(b)) => b,
            (None,    None)    => 0,
        }
    }

    // we'll need to capture the latest win-snap-dat
    let (xy, hwnd) = (MousePointer::pos(), win_get_fgnd());
    ks.capture_win_snap_dat (xy, hwnd, None);

    let wsd = ks.win_snap_dat.read().unwrap();
    let wres = rect_to_edges(&wsd.rect);
    use RectEdgeSide::*;
    let (dx,dy) = match side_t {
        Top    => (0, snap_dir (&wres.top,     wsd.padding.top,    &wres.bottom, -wsd.padding.bottom, &wsd.edge_lists.horiz, wsd.workarea.top,    false)),
        Bottom => (0, snap_dir (&wres.bottom, -wsd.padding.bottom, &wres.top,     wsd.padding.top,    &wsd.edge_lists.horiz, wsd.workarea.bottom, true )),
        Left   => (   snap_dir (&wres.left,    wsd.padding.left,   &wres.right,  -wsd.padding.right,  &wsd.edge_lists.vert,  wsd.workarea.left,   false), 0),
        Right  => (   snap_dir (&wres.right,  -wsd.padding.right,  &wres.left,    wsd.padding.left,   &wsd.edge_lists.vert,  wsd.workarea.right,  true ), 0),
    };
    win_move_to ( wsd.hwnd,
        wsd.rect.left + dx,
        wsd.rect.top + dy,
        wsd.rect.right - wsd.rect.left,
        wsd.rect.bottom - wsd.rect.top
    );
}


/// Since we want to be able to 'snap' back to sizes just before attempting a resize-snap, we'll cache the pre-snap frame and
/// inject its edges for the resize-snap operation .. ofc only applies for the last hwnd/snap, but improves usability noticeably
#[derive (Debug, Copy, Clone)]
struct ResizeSnapAnchor {
    hwnd     : Hwnd,
    pre_snap : RECT,
    snapped  : RECT,
}
impl ResizeSnapAnchor {
    // the anchor is usable only for the same hwnd, and if the last recorded snapped frame matches cur frame
    // (Note: since win-move is async, if see issues w lag and lost/moved anchors, can revisit here to add more protections)
    fn valid (&self, hwnd:Hwnd, frame:&RECT) -> bool {
        self.hwnd == hwnd && self.snapped == *frame
    }
}
static resize_snap_anchor : LazyLock <Mutex <Option <ResizeSnapAnchor>>> = LazyLock::new (|| Mutex::new(None));


/// Resize the foreground window by snapping its right edge (Left/Right) or bottom edge (Top/Bottom)
/// to the nearest edge within workarea and OS minimum constraints.
pub fn snap_resize_closest_edge_side (ks:KSR, side_t:RectEdgeSide) {

    fn snap_resize (edge:&Edge, pad_v:i32, anchor:&Edge, anchor_pad:i32, edges:&[Edge], bound:i32, min_span:i32, extend:bool) -> i32 {
        let edge_frame = edge.xy + pad_v;
        if extend {
            if edge_frame >= bound { return 0 }
            snap_edge (edge, pad_v, edges, edge_frame, bound, Some(bound)).unwrap_or(0)
        } else {
            let min_xy = (anchor.xy + anchor_pad) + min_span;
            snap_edge (edge, pad_v, edges, min_xy, edge_frame, None).unwrap_or(0)
        }
    }

    let (xy, hwnd) = (MousePointer::pos(), win_get_fgnd());
    ks.capture_win_snap_dat (xy, hwnd, None);

    let wsd = ks.win_snap_dat.read().unwrap();
    let wres = rect_to_edges(&wsd.rect);
    let cur_frame = RECT {
        left   : wsd.rect.left   + wsd.padding.left,
        top    : wsd.rect.top    + wsd.padding.top,
        right  : wsd.rect.right  - wsd.padding.right,
        bottom : wsd.rect.bottom - wsd.padding.bottom,
    };

    let mut anchor_guard = resize_snap_anchor.lock().unwrap();
    let pre_snap = match anchor_guard.as_ref() {
        Some (a) if a.valid (wsd.hwnd, &cur_frame) => a.pre_snap,
        _ => cur_frame,     // a fresh sequence starts from wherever the window is right now
    };

    // the sequence's start frame contributes just one more candidate edge alongside the real ones
    // (and we skip it when it's already the edge we're resizing from, as that can never be a snap)
    let mut vert  = wsd.edge_lists.vert.clone();
    let mut horiz = wsd.edge_lists.horiz.clone();
    use RectEdgeSide::*;
    match side_t {
        Left | Right => if pre_snap.right != cur_frame.right {
            vert  .push ( Edge { xy: pre_snap.right,  tl: pre_snap.top,  br: pre_snap.bottom } )
        },
        Top  | Bottom => if pre_snap.bottom != cur_frame.bottom {
            horiz .push ( Edge { xy: pre_snap.bottom, tl: pre_snap.left, br: pre_snap.right  } )
        },
    }

    let (min_w, min_h) = unsafe { (GetSystemMetrics(SM_CXMINTRACK), GetSystemMetrics(SM_CYMINTRACK)) };
    let (dx, dy) = match side_t {
        Left   => (   snap_resize (&wres.right,  -wsd.padding.right,  &wres.left, wsd.padding.left, &vert,  wsd.workarea.right,  min_w, false), 0),
        Right  => (   snap_resize (&wres.right,  -wsd.padding.right,  &wres.left, wsd.padding.left, &vert,  wsd.workarea.right,  min_w, true ), 0),
        Top    => (0, snap_resize (&wres.bottom, -wsd.padding.bottom, &wres.top,  wsd.padding.top,  &horiz, wsd.workarea.bottom, min_h, false)),
        Bottom => (0, snap_resize (&wres.bottom, -wsd.padding.bottom, &wres.top,  wsd.padding.top,  &horiz, wsd.workarea.bottom, min_h, true )),
    };
    if dx == 0 && dy == 0 { return }

    let snapped = RECT { right: cur_frame.right + dx, bottom: cur_frame.bottom + dy, ..cur_frame };
    *anchor_guard = Some (ResizeSnapAnchor { hwnd: wsd.hwnd, pre_snap: pre_snap, snapped });
    drop (anchor_guard);

    win_move_to ( wsd.hwnd,
        wsd.rect.left,
        wsd.rect.top,
        wsd.rect.right  - wsd.rect.left + dx,
        wsd.rect.bottom - wsd.rect.top  + dy
    );
}


pub fn jiggle_window (hwnd:Hwnd) {
    thread::spawn ( move || {
        let rect = win_get_window_rect(hwnd);
        win_move_to (hwnd, rect.left + 5, rect.top + 5, rect.right - rect.left, rect.bottom - rect.top);
        thread::sleep (time::Duration::from_millis(100));
        win_move_to (hwnd, rect.left, rect.top, rect.right - rect.left, rect.bottom - rect.top);
    } );
}






pub fn capture_win_snap_dat (ks:KSR, pointer:Point, hwnd:Hwnd, win_grp: Option<WinGroups_E>) -> WinSnapDat {
    // first set thread dpi-aware in case we're on some spawned thread not inited w that (unlike our event queues)
    win_set_thread_dpi_aware();

    // we'll want all the windows to calc the current set of visible edge sections to enable snapping on
    // NOTE that we want as little time gap between these and self-hwnd query to avoid picking up moving mouse translation in these
    let mut rects = gather_win_rects(hwnd);
    // and now lets get more data for this hwnd
    let rect = win_get_window_rect (hwnd);
    let frame = win_get_window_frame (hwnd);
    let padding = calc_window_padding (&rect, &frame);
    let win_placement = win_get_placement (hwnd);

    // we'll want to store rects for any group windows to make mirrored moves if in grp mode
    let mut grp_rects : FxHashMap <Hwnd, RECT> = FxHashMap::default();
    if let Some(wg) = win_grp {
        if ks.mode_states.some_q1234_mode_active.is_set() &&  ks.win_groups.grp_contains (wg,hwnd) {
            let wgs = FxHashSet::from_iter (ks.win_groups.get_grp_hwnds(wg));
            rects .iter() .for_each ( |(h,r)| {
                if wgs.contains(h) { let _ = grp_rects.insert(*h,*r); }
            } );
    } }
    // plus lets get the full workable area of the screen (which gets used to add screen edges to edge-list, and filter those beyond)
    // we'll also use that as cheap dpi-awareness mechanism by setting snap threshold to 2% of screen height
    let workarea = win_get_work_area();
    let snap_thresh = ((workarea.bottom - workarea.top) / 50) as u32;

    // we'll filter out grp rects (if applicable) from edgelists calc .. (wont snap to those as they move together)
    rects .retain (|(h,_)| !grp_rects.contains_key(h));

    // lets finally calculate our visible edges lists ..
    let edge_lists = rects_to_viz_edgelists (&mut rects, &workarea);

    // and thats it, can store it all away so the actual pointer-move callbacks can be fast!
    WinSnapDat { hwnd, rect, padding, win_placement, workarea, snap_thresh, pointer, edge_lists, win_grp, grp_rects }
}




fn calc_window_padding (rect:&RECT, frame:&RECT) -> RECT {
    RECT {  // rect includes padding of the 'drop shadow' around the frame
        left   : ( rect.left   -  frame.left   ).abs(),
        top    : ( rect.top    -  frame.top    ).abs(),
        right  : ( rect.right  -  frame.right  ).abs(),
        bottom : ( rect.bottom -  frame.bottom ).abs(),
    }
}



fn rect_to_edges (rect:&RECT) -> RectEdges {
    let left   = Edge { xy: rect.left,   tl: rect.top,  br: rect.bottom };
    let top    = Edge { xy: rect.top,    tl: rect.left, br: rect.right  };
    let right  = Edge { xy: rect.right,  tl: rect.top,  br: rect.bottom };
    let bottom = Edge { xy: rect.bottom, tl: rect.left, br: rect.right  };
    RectEdges { left, top, right, bottom }
}
fn _rects_to_edgelists (rects: &[RECT]) -> RectEdgeLists {
    let mut rels = rects .iter() .map (rect_to_edges) .fold ( RectEdgeLists::new_w_capacity (rects.len()), |mut rels, re| {
        rels.vert.push(re.left); rels.horiz.push(re.top); rels.vert.push(re.right); rels.horiz.push(re.bottom);
        rels
    } );
    RectEdgeLists { vert: reduce_edge_sects(&mut rels.vert), horiz: reduce_edge_sects(&mut rels.horiz)}
}

fn rects_to_viz_edgelists (rects: &mut [(Hwnd, RECT)], wa: &RECT) -> RectEdgeLists {
    // Note: we rely on the assumption here that the rects are straight from win-enum call and are therefore in z-order
    // we're also going to filter out any edge beyond our work-area, as we want to limit snapping to those bounds
    let mut viz_edge_lists = RectEdgeLists::new_w_capacity (2 * rects.len()); // x2 because we make horiz/vert vecs each w 2 edges per rect
    for i in 0 .. rects.len() {
        let rect_edges = rect_to_edges(&rects[i].1);
        rects[..i] .sort_unstable_by_key ( |(_,r)| -(r.right - r.left) * (r.bottom - r.top) );
        // ^^ sorting by decreasing area ensures we check the largest windows first (as they're most likely to occlude)
        // .. (and since we only need to re-sort the section before our cur iteration location, it's safe to do in place!)
        let edges_v = vec![rect_edges.left, rect_edges.right] .into_iter() .filter (|e| e.xy >= wa.left && e.xy <= wa.right) .collect();
        let edges_h = vec![rect_edges.top, rect_edges.bottom] .into_iter() .filter (|e| e.xy >= wa.top && e.xy <= wa.bottom) .collect();
        viz_edge_lists.vert  .append ( &mut calc_edges_viz_sects (edges_v, true,  &rects[..i]) );
        viz_edge_lists.horiz .append ( &mut calc_edges_viz_sects (edges_h, false, &rects[..i]) );
    };
    let wa_edges = rect_to_edges(wa);
    viz_edge_lists.vert.push(wa_edges.left); viz_edge_lists.vert.push(wa_edges.right);
    viz_edge_lists.horiz.push(wa_edges.top); viz_edge_lists.horiz.push(wa_edges.bottom);
    viz_edge_lists.vert  = reduce_edge_sects (&mut viz_edge_lists.vert);
    viz_edge_lists.horiz = reduce_edge_sects (&mut viz_edge_lists.horiz);
    //println!("\n{:#?}\n",(&viz_edge_lists.vert));
    viz_edge_lists
}

fn calc_edges_viz_sects (sects:Vec<Edge>, is_vert:bool, rects: &[(Hwnd, RECT)]) -> Vec<Edge> {
    //println!("\nrects-len: {:#?}",(rects.len()));
    // if we've already gone through all the rects above us, we're done
    if rects.is_empty() { return sects }
    // else we'll calc the viz results from the current rect
    let sects_viz = sects .iter() .flat_map (|&edge| {
        calc_edge_viz_sects_for_rect (&edge, is_vert, rects.first().unwrap())
    } ) .collect::<Vec<Edge>>();
    //println!("\nsects-viz: {:#?}",(sects_viz));
    // and again, if nothing is viz anymore, we're done for this edge
    if sects_viz.is_empty() { return sects_viz }
    // else we'll recurse down the remaining rects underneath it (but above our edges z layer)
    calc_edges_viz_sects (sects_viz, is_vert, &rects[1 ..])
}

fn calc_edge_viz_sects_for_rect (edge:&Edge, is_vert:bool, hrect: &(Hwnd, RECT)) -> Vec<Edge> {     //println!("\n{:#?}",(edge,rect));
    let (_, rect) = hrect;
    if is_vert {
        if edge.xy <= rect.left || edge.xy >= rect.right { return vec![*edge] }
        calc_edge_viz_sects_for_bounds (edge, &Bounds {low: rect.top, high: rect.bottom} )
    } else {
        if edge.xy <= rect.top || edge.xy >= rect.bottom { return vec![*edge] }
        calc_edge_viz_sects_for_bounds (edge, &Bounds {low: rect.left, high: rect.right} )
    }
}

fn calc_edge_viz_sects_for_bounds (edge:&Edge, bounds:&Bounds) -> Vec<Edge> {
    //let bounds = bounds.ordered();    // prob can skip this redundant check as only calls from our own fns get here
    // Note: we assume that by the time we're here there must be occlusion (so we should end up with either one or two shorter edges)
    let mut edges = Vec::<Edge>::with_capacity(2);
    if edge.tl < bounds.low  { edges .push ( Edge { xy:edge.xy, tl:edge.tl,     br:bounds.low } ) }
    if edge.br > bounds.high { edges .push ( Edge { xy:edge.xy, tl:bounds.high, br:edge.br    } ) }
    //println!("\n{:#?}",(edge,bounds,&edges));
    edges
}


fn reduce_edge_sects(edges: &mut [Edge]) -> Vec<Edge> {
     use itertools::Itertools;      // for group_by trait
    // Note that this only works for edges of the same type (cant mix horiz and vert edges)
    // Our goal is to make only a single pass through groups of edges at the same displacement sorted by linear dim (x for vert, y for horiz)
    // .. then we can start going through the sorted list combining edges where possible or else starting new sections
    let mut reduced = Vec::new();
    edges .sort_unstable_by_key (|e| (e.xy, e.tl));
    // ^^ sorting by displacement first, then by start of section means we can do everything in one pass
    edges.iter() .group_by (|e| e.xy) .into_iter() .for_each ( |(_xy, mut grp)| {
        // for each grp, we seed its portion of reduced edge-list with its first edge
        // (we'll maintain the invariant that the last edge in reduced list is the leftmost/topmost edge for cur group)
        reduced .push (*grp.next().unwrap());
        // ^^ this unwrap should be safe as otherwise there wouldnt be this group in the first place
        grp .for_each (|e| {
            let r_last = reduced.last_mut().unwrap();
            // edges in a grp are tl-sorted, so we'll have e.tl >= r_last.tl, so we need only check against r_last.br
            if r_last.br < e.tl {         // i.e. there's a gap between last edge in reduced list and cur edge
                reduced.push(*e);         //   .. so insert it as new segment
            } else if r_last.br < e.br {  // i.e. there's overlap between last edge in reduced list and cur edge
                r_last.br = e.br;         //   .. so elongate the last segment in reduced list
            } else { }                    // i.e. this edge is completely within our last reduced edge .. so do nothing
        } );
    } );
    reduced
}

fn snap_to_edge_rect_delta (wr:&RECT, wsd:&WinSnapDat) -> RECT {
    let wres = rect_to_edges(wr);
    // we'll calc delta to snap for each window edge (similar to how the pad rect is specified)
    let d_left   = snap_to_edgelist_nearest__delta (&wres.left,    wsd.padding.left,   &wsd.edge_lists.vert,  wsd.snap_thresh);
    let d_top    = snap_to_edgelist_nearest__delta (&wres.top,     wsd.padding.top,    &wsd.edge_lists.horiz, wsd.snap_thresh);
    let d_right  = snap_to_edgelist_nearest__delta (&wres.right,  -wsd.padding.right,  &wsd.edge_lists.vert,  wsd.snap_thresh);
    let d_bottom = snap_to_edgelist_nearest__delta (&wres.bottom, -wsd.padding.bottom, &wsd.edge_lists.horiz, wsd.snap_thresh);
    // and package that up in a RECT (although the data in it are individual independent possible snap deltas for each edge)
    RECT { left: d_left, top: d_top, right: d_right, bottom: d_bottom }
}


fn snap_to_edgelist_nearest__delta (win_edge:&Edge, pad_v:i32, edges:&[Edge], thresh:u32) -> i32 {
    let delta = edges .iter() .fold ( i32::MAX,  |delta_acc, edge| {
        let delta_e = edge.xy - win_edge.xy - pad_v;
        if { delta_e.abs() < delta_acc.abs()
            && edge.br >= win_edge.tl
            && edge.tl <= win_edge.br
        } { delta_e } else { delta_acc }
    } );
    if delta.abs() < thresh as i32 { delta } else { 0 }
}





// we'll use a static rwlocked vec to store child-windows from callbacks, and a mutex to ensure only one child-windows call is active
static enum_rects : LazyLock <RwLock <Vec <(Hwnd,RECT)>>> = LazyLock::new (|| RwLock::new (vec!()) );
static enum_rects_lock : LazyLock <Mutex <()>> = LazyLock::new (|| Mutex::new(()));


fn gather_win_rects (wsd_hwnd: Hwnd) -> Vec<(Hwnd, RECT)> { unsafe {
    use windows::Win32::UI::WindowsAndMessaging::EnumWindows;
    let lock = enum_rects_lock.lock().unwrap();
    *enum_rects.write().unwrap() = Vec::with_capacity(50);   // setting up some excess capacity to reduce reallocations
    let _ = EnumWindows ( Some(enum_windows_callback), LPARAM(wsd_hwnd.0) );
    let rects = enum_rects.read().unwrap().clone();
    drop(lock);
    rects
} }

pub unsafe extern "system" fn enum_windows_callback (hwnd:HWND, wsd_hwnd:LPARAM) -> BOOL {
    let retval = BOOL (true as i32);

    if  wsd_hwnd.0 == hwnd.0 as isize         { return retval }        // ignore self window for snap calcs

    if !check_window_visible   (hwnd.into())  { return retval }
    if  check_window_cloaked   (hwnd.into())  { return retval }

    if !check_if_app_window (hwnd.into()) {
        if  check_window_has_owner (hwnd.into())  { return retval }
        if  check_if_tool_window   (hwnd.into())  { return retval }
        //if check_window_style (hwnd.into(), WS_EX_TOOLWINDOW | WS_EX_TRANSPARENT ) { return retval }
    }
    if win_check_minimized(hwnd.into()) { return retval }

    //tracing::debug!("{:?}",(hwnd, win_get_window_frame(hwnd.into()), get_exe_by_hwnd(hwnd.into()), get_win_class_by_hwnd(hwnd.into())));

    let frame = win_get_window_frame (hwnd.into());

    enum_rects.write().unwrap() .push ((hwnd.into(),frame));

    retval
}







