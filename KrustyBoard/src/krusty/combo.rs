#![allow (non_camel_case_types, non_snake_case, non_upper_case_globals)]

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::Instant;

use crate::*;




#[derive (Eq, PartialEq, Hash, Copy, Clone)]
/// represents the actual Combo, and impls generation from ComboGens (to store in combo-map) or from active states-flags
pub struct Combo {
    _private:(),
    pub bmk : BindingsMapKey,
    pub first_stroke : ComboHash,
    pub states_bits  : ComboStatesBits,
    pub wc_mask_bits : ComboWildcardsMask,
}



// Combo-States-Bits accounting :
// expected ordering .. [caps, mks-left, mks-right, ms*, caps-dbl, mks-dbl-left, mks-dbl-right, ms*-dbl]
// mod-keys ordering .. [Alt, Ctrl, Shift, Win]
// mode-states ordering .. [ msE, msD, msF, msR,  msQ, ms1, ms2, ms3, ms4]
// adds up to .. (1 + 4*2 + 4 + 5) * 2  =  18*2  =  36
// debug printout sample : [C.AčSW.AčSW.EDFR.Q1234.C.AčSW.AčSW.EDFR.Q1234]
// (note that l/r unspecified keys (ctrl/alt/shift/win) get mapped out to l/r/lr expansions, so mod-key-bits only need the l/r bits)
//
#[derive (Debug, Default, Copy, Clone, Eq, PartialEq, Hash)]
pub struct ComboStatesBits (u64);




#[derive (Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct ComboWildcardsMask (u64);


impl ComboWildcardsMask {
    pub fn NONE () -> Self { Self (u64::MAX) }
    pub fn is_NONE (&self) -> bool { self.0 == u64::MAX }
    pub fn inverted (bits:u64) -> Self { Self (u64::MAX ^ bits ) }
}
impl std::default::Default for ComboWildcardsMask {
    fn default() -> Self { Self (u64::MAX) }
}




/// ComboHash is a simple new-type containing the hash value of the combo
#[derive (Default, Copy, Clone, Eq, PartialEq, Hash)]
pub struct ComboHash (u64);

impl ComboHash {
    pub fn wrapped (hash:u64) -> ComboHash { ComboHash(hash) }
    pub fn is_empty (&self) -> bool { self.0 == 0 }
}
impl std::fmt::Debug for ComboHash {
    fn fmt (&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write! (f, "Fsc(0x{:X})", &self.0)
    }
}



/// ComboHash-Atomic holds a ComboHash value atomically
#[derive (Debug, Default)]
pub struct ComboHashAtomic ( AtomicU64 );

impl ComboHashAtomic {
    pub fn get (&self) -> ComboHash {
        ComboHash ( self.0 .load (Ordering::Relaxed) )
    }
    pub fn is_empty (&self) -> bool {
        self.get().is_empty()
    }

    pub fn check_match <ICH> (&self, ch:ICH) -> bool where ICH : Into<ComboHash> {
        self.get() == ch.into()
    }
    pub fn store (&self, ch:ComboHash) {
        self.0 .store (ch.0, Ordering::Relaxed)
    }
    pub fn clear (&self) {
        self.0 .store (ComboHash::default().0, Ordering::Relaxed)
    }
}




/// ComboCond is an arc wrapped fn that should return true if the combo's trigger pre-condition is satisfied
pub type ComboCond = Arc < dyn Fn (&'static KrustyState, &Event, &FgndInfo) -> bool + Send + Sync + 'static >;


/// helper fn to generate a ComboCond
pub fn combo_cond <CCFN> (ccfn:CCFN) -> ComboCond
    where CCFN : Fn (&'static KrustyState, &Event, &FgndInfo) -> bool + Send + Sync + 'static
{
    Arc::new ( move |ks, ev, fg| { ccfn (ks, ev, fg) } )
}

/// helper fn to generate a ComboCond for fgnd check condition
pub fn fg_cond <FGFN> (fgfn:FGFN) -> ComboCond
    where FGFN : Fn (&FgndInfo) -> bool + Send + Sync + 'static
{
    Arc::new ( move |_ks, _ev, fg| { fgfn (fg) } )
}

/// helper fn to generate a ComboCond for ks check condition
pub fn ks_cond <KSFN> (ksfn:KSFN) -> ComboCond
    where KSFN : Fn (&'static KrustyState) -> bool + Send + Sync + 'static
{
    Arc::new ( move |ks, _ev, _fg| { ksfn (ks) } )
}

/// helper fn to generate a ComboCond for event check condition
pub fn ev_cond <EVFN> (evfn:EVFN) -> ComboCond
    where EVFN : Fn (&Event) -> bool + Send + Sync + 'static
{
    Arc::new ( move |_ks, ev, _fg| { evfn (ev) } )
}





/// ComboValue is the 'value' part of the combos_map entry that holds the AF, the combo creation time, and the optional trigger condition
pub(crate) struct ComboValue {
    _private : (),

    /// The timestamp Instant of creation .. useful for sorting
    pub(crate) stamp : Instant,

    /// Any wildcard mask for the combo is also tucked here at storage time (for match time disambiguation)
    pub(crate) wc_mask : ComboWildcardsMask,

    /// The action function to be executed when this combo triggers
    pub(crate) af : AF,

    /// Optional condition that must be valid for this combo to trigger
    pub(crate) cond : Option <ComboCond>,

    /// The dbl_tap flag marks whether this combo should only trigger upon double-tap of the trigger-key
    pub(crate) dbl_tap : bool,

    /// The no_rpt flag when enabled, suppresses activation of this combo for triggering key-repeats
    pub(crate) no_rpt : bool,
}

impl ComboValue {
    fn new (wc_mask:ComboWildcardsMask, af:AF, cond:Option<ComboCond>, dbl_tap:bool, no_rpt:bool) -> ComboValue {
        ComboValue { _private:(), stamp:Instant::now(), wc_mask, af, cond, dbl_tap, no_rpt }
    }
}





/// represents the actual Combo, and impls generation from ComboGens (to store in combo-map) or from active states-flags
impl Combo {

    // pub fn new (bmk, ??) -> Combo { }
    // ^^ no new fn, as we only want to gen combos via gen_combos which does a bunch of proc first

    pub(crate) fn has_wildcards (&self) -> bool {
        !self.wc_mask_bits.is_NONE()
    }
    pub(crate) fn strip_wildcards (&self) -> Combo {
        Combo { wc_mask_bits: ComboWildcardsMask::NONE(),  ..*self }
    }
    pub(crate) fn check_wildcard_eqv (&self, states_bits : ComboStatesBits) -> bool {
        self.wc_mask_bits.0 & states_bits.0 == self.states_bits.0
    }


    /// generate the combo bit-map for the current runtime state (incl the active key and ks state flags)
    pub(crate) fn gen_cur_combo (bmk:BindingsMapKey, ks:KSR) -> Combo {
        // note: this is in runtime hot-path .. (unlike the make_combo_*_states_bitmap fns used while building combos-table)
        let wc_mask_bits = ComboWildcardsMask::NONE();
        let first_stroke = ComboHash::default();
        let states_bits = ComboStatesBits (
            // first the key-down states for caps, mod-keys, and mode-state-keys
            [ ks.mod_keys.caps.down.is_set() ] .into_iter()
            .chain ( ks.mod_keys.ordered_unif_modkeys()    .map (|mk| mk.down.is_set()) )
            .chain ( ks.mode_states.ordered_mode_states()  .map (|ms| ms.down.is_set()) )
            // next, their dbl_tap states
            .chain ( [ ks.mod_keys.caps.dbl_tap.is_set() ] )
            .chain ( ks.mod_keys.ordered_unif_modkeys()    .map (|mk| mk.dbl_tap.is_set()) )
            .chain ( ks.mode_states.ordered_mode_states()  .map (|ms| ms.dbl_tap.is_set()) )
            // we'll progressively shift the bits and pack them into a u64
            .enumerate() .fold ( 0, |a, (ei,e)| a | ((e as u64) << (ei as u8)) )
        );
        Combo { _private:(), bmk, states_bits, wc_mask_bits, first_stroke }
    }
    pub (crate) fn gen_fsc_combo (combo:&Combo, first_stroke:ComboHash) -> Combo {
        Combo { first_stroke, ..*combo }
    }



    fn fan_lr (mks:Vec<ModKey>) -> Vec<Vec<ModKey>> {
        // we'll expand out this mod-vec into vec-of-vec with all L/R optional mods fanned out into vec-of-vecs with L, R, or L+R versions
        let mut mvs : Vec<Vec<ModKey>> = Vec::new();
        mvs.push(mks);      // prepare seed vec-of-vec with initial mods-vec
        ModKeys::static_lr_mods_triplets() .iter() .for_each ( |&(lrmk, lmk, rmk)| {
            // expand repeatedly for each lrmk, consuming the list and replacing with expanded version (w/o cloning)
            let mut mvs_exp: Vec<Vec<ModKey>> = Vec::new();
            mvs .drain(..) .for_each ( |mv| {
                if mv.contains(&lrmk) {
                    // if a vec had this l/r mod (e.g. alt), we'll instead gen three mod vecs having (lalt, ralt, lalt && ralt)
                    let mut vlr = mv.iter() .filter (|&&m| m != lrmk && m != lmk && m != rmk) .copied().collect::<Vec<_>>();
                    let (mut vl, mut vr) = (vlr.clone(), vlr.clone());
                    vl.push(lmk); mvs_exp.push(vl);
                    vr.push(rmk); mvs_exp.push(vr);
                    vlr.push(lmk); vlr.push(rmk); mvs_exp.push(vlr);
                } else {
                    mvs_exp.push(mv)
                }
            } );
            // swap in this expanded vec-of-vec for the next loop iteration (w the next lrmk)
            mvs = mvs_exp;
        } );
        mvs
    }

    fn finalize_combo_gen (mut cg:CG, ks:KSR) -> CG {
        // before we gen combos from these, lets make useful updates to the combo-gen as the final prep step ..
        // first we'll auto-add any mode-keys's state to its own key-down combos (as the flags will be set on before we get to combo proc)
        // .. and also set it to no-consume .. (so the key can repeat itself, unless disabled via no_rpt)
        if let BindingsMapKey::key_ev_bmkt (key, KbdEv_MapKey_T::KeyEventCb_KeyDown) = cg.get_bmk() {
            for ms in ks.mode_states.ordered_mode_states() {
                if ms.key() == Some(key) {
                    if !cg.dat.modes.contains(&ms.ms_t) { cg.dat.modes.push(ms.ms_t) }
                    if cg.dat.dbl_tap && !cg.dat.modes.contains(&ms.ms_dbl_t) { cg.dat.modes.push(ms.ms_dbl_t) }
                    cg = cg.msk_nc();
            } }
        }
        // we'll also add mod-keys to their double-tap combos (as our dbl-tap combos fire while the second tap is still held down)
        // .. or if the modkey itself is the trigger key for the combo
        ks.mod_keys.ordered_unif_modkeys() .into_iter() .map (|umk| (umk.mk, umk.mk_dbl))
            .chain ([(ModKey::caps, ModKey::caps_dbl)]) .for_each ( |(mk,mk_dbl)|
        {
            if !cg.dat.mks.contains(&mk) && (
                cg.dat.mks.contains(&mk_dbl) || KbdKey::try_from(mk).ok() == KbdKey::try_from(cg.st.bmk).ok()
            ) {
                cg.dat.mks.push(mk)
            }
        } );
        // and similarly for double-taps on mode-states, we'll add the non-dbl mode as well
        ks.mode_states.ordered_mode_states() .into_iter() .for_each ( |ms| {
            if cg.dat.modes.contains(&ms.ms_dbl_t) && !cg.dat.modes.contains(&ms.ms_t) {
                cg.dat.modes.push(ms.ms_t)
            }
        } );
        cg
    }


    /// Generate one or more combos from this ComboGen (w/ key-dwn consuming behavior as specified during construction)
    pub(crate) fn gen_combos (mut cg:CG, ks:KSR) -> Vec<Combo> {
        // we'll set up helper functions to get the bits for the states bitmap, and the wildcards mask
        fn get_modkey_bit_and_wc (cg:&CG, emks:&[ModKey], mk:ModKey) -> (bool, bool) {
            let mut wc = false;
            if let Some(v) = cg.dat.wc_mks.as_ref() {
                if (v.is_empty() && !emks.contains(&mk)) || v.contains(&mk) { wc = true }
            }
            (wc, emks.contains(&mk))
        }
        fn get_mode_bit_and_wc (cg:&CG, md:ModeState_T) -> (bool, bool) {
            let mut wc = false;
            if let Some(v) = cg.dat.wc_modes.as_ref() {
                if (v.is_empty() && !cg.dat.modes.contains(&md)) || v.contains(&md) { wc = true }
            }
            (wc, cg.dat.modes.contains(&md))
        }

        // and a helper fn to generate a combo given a set of lrmk expanded modkeys
        fn gen_exp_mks_combo (cg:&CG, emks:&[ModKey], ks:KSR) -> Combo {
            let (wc_bits, states_bits) = {
                // first the key-down states for caps, mod-keys, and mode-state-keys
                [ get_modkey_bit_and_wc (cg, emks, ModKey::caps) ] .into_iter()
                .chain ( ks.mod_keys.ordered_unif_modkeys()    .map (|mk| get_modkey_bit_and_wc (cg, emks, mk.mk)) )
                .chain ( ks.mode_states.ordered_mode_states()  .map (|ms| get_mode_bit_and_wc (cg, ms.ms_t)) )
                // next, their dbl_tap states
                .chain ( [ get_modkey_bit_and_wc (cg, emks, ModKey::caps_dbl) ] )
                .chain ( ks.mod_keys.ordered_unif_modkeys()    .map (|mk| get_modkey_bit_and_wc (cg, emks, mk.mk_dbl)) )
                .chain ( ks.mode_states.ordered_mode_states()  .map (|ms| get_mode_bit_and_wc (cg, ms.ms_dbl_t)) )
                // we'll progressively shift the bits and pack into u64 for the states-bits and wildcard mask-bits
                .enumerate() .fold ( (0,0) , |(aw,ab), (ei, (w,b))| {
                    let acc_w = aw | ((w as u64) << (ei as u8));  // accumulate the mask bits
                    let acc_b = ab | ((b as u64) << (ei as u8));  // accumulate the states bits
                    (acc_w, acc_b)
                } )
            };
            let wc_mask_bits = ComboWildcardsMask::inverted (wc_bits);
            let states_bits = ComboStatesBits (states_bits);
            Combo { _private:(), bmk:cg.get_bmk(), first_stroke:cg.dat.first_stroke, states_bits, wc_mask_bits }
        }

        // before sending off to combo lrmk expansion, lets expand any specified wildcard L/R agnostic modkeys
        // (note that leaving the l/r agnostic versions (alt,ctrl,shift,win) in the vec is fine, as they get ignored during bitmap generation
        if let Some(ref mut mks) = cg.dat.wc_mks {
            ModKeys::static_lr_mods_triplets() .iter() .for_each ( |&(lrmk, lmk, rmk)| {
                if mks.contains(&lrmk) {
                    if !mks.contains(&lmk) { mks.push(lmk) };
                    if !mks.contains(&rmk) { mks.push(rmk) };
                }
            } );
        }
        //cg.dat.wc_mks = cg.dat.wc_mks .map(Self::exp_wildcard_lrmks);
        // finally, we can expand on specified L/R agnostic mod-keys if any, and collect the generated combos
        Combo::fan_lr (cg.dat.mks.clone()) .iter() .map (|emks| gen_exp_mks_combo(&cg,emks, ks)) .collect::<Vec<Combo>>()
    }



    /// will wrap an action-gen (typically for key-type), with appropriate active/inactive actions for any
    /// modkeys specified (or not-specified) in the ActionGen builder. <br>
    /// Further, if a combo-gen is provided, will appropriately wrap modkey or mode-key consumption wrappers around the action
    /// (the consumption wrapper marks the keys as consumed, which typically suppresses their key-repeat and/or release events)
    pub(crate) fn gen_af (ag:&AG, cgo:Option<&CG>, ks:KSR) -> AF {
        // note-1: there's inefficiency below (gets by using static lists rather than a map), but it's just for ahead-of-time AF gen
        // note-2: this will only wrap actions using L-mod-keys .. hence there's still utility in wrapping consuming AF after this
        // note-3: this left-mk wrapping would be amiss if we had a left-blocked but right-managed mk pair (which we dont intend to have)
        // note-4: reminder that e.g. we have ralt blocked, and lalt managed .. and its still ok to specify ralt in combo-gen (sending out)
        fn triplet_contains (mks:&[ModKey], lrmk:&ModKey, lmk:&ModKey, rmk:&ModKey) -> bool {
            mks.contains(lrmk) || mks.contains(lmk) || mks.contains(rmk)
        }
        fn ag_triplet_contains (ag:&AG, lrmk:&ModKey, lmk:&ModKey, rmk:&ModKey) -> bool {
            ag.check_mks_contains(lrmk) || ag.check_mks_contains(lmk) || ag.check_mks_contains(rmk)
        }
        let mut af = ag.get_af();
        ModKeys::static_lr_mods_triplets() .iter() .for_each ( |(lrmk,lmk,rmk)| { // for each triplet
            ks.mod_keys.ordered_unif_modkeys() .iter() .filter (|umk| umk.mk == *lmk) .for_each (|umk| { // for the left-matching umk
                // ^^ we filtered for the modkey match on the triplet as the 'left' key (so we'll only ever wrap left mks)
                if ag_triplet_contains (ag, lrmk, lmk, rmk) {
                    // so we're on a triplet where one among its lr/l/r is in the modkeys set of this combo ..
                    // so if this is managed mk and the wrapping flag is set, we'll wrap in active action, else just direct action
                    if umk.handling.is_managed() && ag.check_mkg_wrap() {
                        af = umk.active_action (af.clone())
                    } else {
                        af = umk.bare_action (af.clone())
                    }
                } else {
                    // we're in a triplet where neither of lr/l/r is in the modkeys set for this combo
                    if umk.handling.is_managed() && ag.check_mkg_wrap() {
                        af = umk.inactive_action(af.clone())
                        // ^^ for managed mk, as this mod-key was not in the list, we wrap inactive action around it
                    } else if umk.handling.is_doubled()
                        && ag.check_mkg_wrap()
                        && cgo.is_some_and (|cg| triplet_contains (&cg.dat.mks, lrmk, lmk, rmk) )
                    {
                        af = umk.masked_released_action (af.clone())
                        // ^^ for doubled-mk (e.g. lwin) specified in combo-gen mks but not in action mks, we'll do a masked release here for robustness
                        // .. in theory, we shouldnt need it, but the OS might have gotten at the held key earlier than our hook, so this helps
                    }
                }
            })
        });
        // now, if we were generating this standalone without a combo-gen, we're done
        if cgo.is_none() { return af }

        // else, if we did have a combo-gen, we'll try to wrap it with any specified mod-key/mode-key consume actions
        let cg = cgo.unwrap();
        if !cg.dat.mod_key_no_consume {
            ks.mod_keys.ordered_unif_modkeys() .iter() .for_each ( |umk| {
                if umk.handling.is_managed() && cg.dat.mks.contains(&umk.mk) { af = umk.keydn_consuming_action (af.clone()) }
            });
        }
        if !cg.dat.mode_kdn_no_consume {
            ks.mode_states.ordered_mode_states() .iter() .for_each ( |ms| {
                if cg.dat.modes.contains(&ms.ms_t) { af = ms.mode_key_consuming_action (af.clone()); }
            } );
        }
        af
    }


    pub fn gen_fsc_hash (cg:&CG, ks:KSR) -> ComboHash {
        // gen combos will generate a bunch of l/r expanded combos, but for matching up a first-stroke, we just need one shared truth
        let hash = Self::gen_combos (Self::finalize_combo_gen (cg.clone(), ks), ks) .first() .map (|c| {
            use std::hash::*;
            let mut hasher = DefaultHasher::new();
            c.hash (&mut hasher);
            hasher.finish()
        } ) .unwrap_or_default();
        ComboHash (hash)
    }

    /// Generate one or more combos/combo-value entries from this ComboGen (w/ key-dwn consuming behavior as specified during construction)
    pub(crate) fn gen_combo_entries (cg:CG, ag:AG, ks:KSR) -> Vec<(Combo, ComboValue)> {
        let cg = Self::finalize_combo_gen (cg, ks);
        let af = Self::gen_af (&ag, Some(&cg), ks);
        let cond = cg.dat.cond.clone();
        let dbl_tap = cg.dat.dbl_tap;
        let no_rpt = cg.dat.repeat_suppressed;

        Self::gen_combos (cg, ks) .into_iter() .map ( |c|
            (c, ComboValue::new (c.wc_mask_bits, af.clone(), cond.clone(), dbl_tap, no_rpt))
        ) .collect()
    }

}





pub struct ComboColorized<'a> (pub &'a Combo);

impl std::fmt::Debug for ComboColorized<'_> {
    fn fmt (&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use colored::*;
        //const bcs_U: &str = "CAčSWAčSWEDFRQ1234CAčSWAčSWEDFRQ1234";
        const bcs_U: &str = "CACSWACSWEDFRQOTTFCACSWACSWEDFRQOTTF";
        const bcs_L: &str = "cacswacswedfrqottfcacswacswedfrqottf";
        fn bits_str (bits:u64) -> String {
            format! ("{bits:064b}") .chars().rev()
                .zip (bcs_U.chars()) .zip (bcs_L.chars())
                .enumerate() .map ( |(i,((b,bcu),bcl))| {
                    let c = if b=='1' {bcu.to_string().yellow()} else {bcl.to_string().dimmed()};
                    let sp = if i==0 || i==4 || i==8 || i==12 || i==17 || i==18 || i==22 || i==26 || i==30 {"."} else {""};
                    c.to_string() + &sp.dimmed().to_string()
                } ) .collect::<String>()
        }
        let mask_str = if !self.0.wc_mask_bits.is_NONE() {
            bits_str (self.0.wc_mask_bits.0 ^ ComboWildcardsMask::NONE().0)
        } else { "".into() };

        let states_str = bits_str (self.0.states_bits.0);
        let bmk = format! ("{:?}", &self.0.bmk).magenta();
        let fsc = format! ("{:X}", &self.0.first_stroke.0);
        let fsc = if fsc.len() > 1 { fsc } else { "".into() };

        write! ( f, "{:20}  {}  {}  {}", bmk, states_str.trim(), mask_str.trim(), fsc.green() )
    }
}
impl std::fmt::Debug for Combo {
    fn fmt (&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let colorized = format! ("{:?}", ComboColorized(self));
        write! (f, "{}", strip_ansi_escapes::strip_str (&colorized))
    }
}
