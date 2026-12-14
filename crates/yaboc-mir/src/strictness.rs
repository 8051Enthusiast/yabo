use fxhash::{FxHashMap, FxHashSet};
use yaboc_base::error::SResult;

use crate::{BBRef, BasicBlock, Function, MirInstr, Place, PlaceRef, Value};

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
pub enum Strictness {
    Strict,
    Lazy,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Use {
    pub strictness: Strictness,
    pub return_origin: bool,
    pub always: bool,
}

impl Use {
    fn sometimes(self) -> Self {
        Use {
            always: false,
            ..self
        }
    }
    fn new_static(strictness: Strictness) -> Self {
        Use {
            strictness,
            return_origin: false,
            always: true,
        }
    }
}

impl std::ops::BitOr for Use {
    type Output = Self;
    fn bitor(self, other: Self) -> Self {
        Use {
            strictness: self.strictness.max(other.strictness),
            return_origin: self.return_origin && other.return_origin,
            always: self.always && other.always,
        }
    }
}

impl std::ops::BitAnd for Use {
    type Output = Self;
    fn bitand(self, other: Self) -> Self {
        Use {
            strictness: self.strictness.max(other.strictness),
            return_origin: self.return_origin && other.return_origin,
            always: self.always || other.always,
        }
    }
}

#[derive(Default, Clone, PartialEq, Eq, Debug)]
pub struct PlaceStrictness {
    map: FxHashMap<PlaceRef, Use>,
}

impl PlaceStrictness {
    fn combine(&self, other: &Self) -> Self {
        let mut map = self.map.clone();
        for (place, branch_use) in &other.map {
            if let Some(old) = map.get_mut(place) {
                *old = *old | *branch_use;
            } else {
                map.insert(*place, branch_use.sometimes());
            }
        }
        for (place, branch_use) in self.map.iter() {
            if !other.map.contains_key(place) {
                map.insert(*place, branch_use.sometimes());
            }
        }
        PlaceStrictness { map }
    }
    fn collect(&mut self, other: &Self) {
        for (place, other_use) in &other.map {
            if let Some(old) = self.map.get_mut(place) {
                *old = *old | *other_use;
            } else {
                self.map.insert(*place, *other_use);
            }
        }
    }
    fn insert(&mut self, place: PlaceRef, new_use: Use) {
        if let Some(old) = self.map.get_mut(&place) {
            *old = *old & new_use;
        } else {
            self.map.insert(place, new_use);
        }
    }
}

pub struct StrictnessCtx<'a> {
    fun: &'a Function,
    pred: Vec<Vec<BBRef>>,
    block_in: Vec<PlaceStrictness>,
    kill: Vec<PlaceStrictness>,
    fixed: PlaceStrictness,
    included: Vec<bool>,
    worklist: Vec<BBRef>,
    active: FxHashSet<BBRef>,
    ran_before: FxHashSet<BBRef>,
}

impl<'a> StrictnessCtx<'a> {
    pub fn new(fun: &'a Function) -> SResult<Self> {
        let pred = fun.preds();
        let num_blocks = fun.iter_bb().count();
        let block_in = vec![PlaceStrictness::default(); num_blocks];
        let kill = vec![PlaceStrictness::default(); num_blocks];
        let mut fixed = PlaceStrictness::default();
        for (place, info) in fun.iter_places() {
            if info.eval {
                fixed.map.insert(place, Use::new_static(Strictness::Strict));
                continue;
            }
            match info.place {
                Place::Value(Value::Stack(_)) => continue,
                _ => fixed.map.insert(place, Use::new_static(Strictness::Lazy)),
            };
        }
        let worklist = fun.success_returns().to_vec();
        let active = worklist.iter().cloned().collect();
        let mut included_worklist = worklist.clone();
        let mut included = vec![false; num_blocks];
        while let Some(bb) = included_worklist.pop() {
            included[bb.as_index()] = true;
            for pred in &pred[bb.as_index()] {
                if !included[pred.as_index()] {
                    included_worklist.push(*pred);
                }
            }
        }
        Ok(StrictnessCtx {
            fun,
            pred,
            block_in,
            kill,
            fixed,
            included,
            worklist,
            active,
            ran_before: Default::default(),
        })
    }

    fn block_out(&self, block: &BasicBlock) -> (PlaceStrictness, Option<PlaceStrictness>) {
        let Some(sucs) = block.ins.last().unwrap().control_flow() else {
            return (PlaceStrictness::default(), None);
        };
        let next = sucs.next;
        let out = self.block_in[next.as_index()].clone();
        let mut fallible_out: Option<PlaceStrictness> = None;
        for suc in sucs
            .successors()
            .filter(|x| self.included[x.as_index()] && *x != next)
        {
            if let Some(o) = fallible_out.as_mut() {
                fallible_out = Some(o.combine(&self.block_in[suc.as_index()]));
            } else {
                fallible_out = Some(self.block_in[suc.as_index()].clone());
            }
        }
        (out, fallible_out)
    }

    fn ins_kills(&self, kill: &mut PlaceStrictness, out: &mut PlaceStrictness, ins: &MirInstr) {
        let (a, b) = match ins {
            MirInstr::IntBin(ret, _, _, _)
            | MirInstr::IntUn(ret, _, _)
            | MirInstr::Comp(ret, _, _, _, _)
            | MirInstr::ConstVal(ret, _)
            | MirInstr::ConstBytes(ret, _)
            | MirInstr::GetAddr(ret, _, _)
            | MirInstr::ApplyArgs(ret, ..)
            | MirInstr::Copy(ret, _, _)
            | MirInstr::LenCall(ret, _, _)
            | MirInstr::ArrayLenCall(ret, _, _)
            | MirInstr::Field(ret, _, _, _)
            | MirInstr::Span(ret, ..)
            | MirInstr::Range(ret, ..) => (Some(*ret), None),
            MirInstr::ParseCall(ret, retlen, ..) => (*ret, *retlen),
            MirInstr::EvalFun(ret, _, _, _) => (*ret, None),
            MirInstr::AssertVal(_, _, _)
            | MirInstr::Branch(_)
            | MirInstr::Return(_)
            | MirInstr::SetDiscriminant(_, _, _) => (None, None),
        };
        for place in a.into_iter().chain(b) {
            if self.fixed.map.contains_key(&place) {
                continue;
            }
            if let Some(strictness) = out.map.remove(&place) {
                kill.insert(place, strictness);
            }
        }
    }

    fn ins_refs(&self, out: &mut PlaceStrictness, ins: &MirInstr) -> SResult<()> {
        let mut insert = |place, strictness| {
            if self.fixed.map.contains_key(&place) {
                return;
            }
            out.insert(place, strictness);
        };
        match ins {
            MirInstr::IntBin(_, _, a, b)
            | MirInstr::Comp(_, _, a, b, _)
            | MirInstr::Span(_, a, b, _)
            | MirInstr::Range(_, a, b, _)
            | MirInstr::ParseCall(_, _, _, _, a, b, _) => {
                insert(*a, Use::new_static(Strictness::Strict));
                insert(*b, Use::new_static(Strictness::Strict));
            }
            MirInstr::IntUn(_, _, a)
            | MirInstr::AssertVal(a, _, _)
            | MirInstr::GetAddr(_, a, _)
            | MirInstr::LenCall(_, a, _)
            | MirInstr::ArrayLenCall(_, a, _)
            | MirInstr::EvalFun(_, a, _, _)
            | MirInstr::Field(_, a, _, _) => {
                insert(*a, Use::new_static(Strictness::Strict));
            }
            MirInstr::ApplyArgs(_, fun, args, _) => {
                insert(*fun, Use::new_static(Strictness::Strict));
                for (place, used) in args.iter() {
                    if *used {
                        insert(*place, Use::new_static(Strictness::Strict));
                    }
                }
            }
            MirInstr::Copy(f, g, _) => {
                if self.fixed.map.contains_key(g) {
                    return Ok(());
                }
                let strictness = if let Some(strictness) = self.fixed.map.get(f) {
                    *strictness
                } else if let Some(strictness) = out.map.get(f) {
                    *strictness
                } else {
                    Use {
                        strictness: Strictness::Lazy,
                        return_origin: false,
                        always: true,
                    }
                };
                out.insert(*g, strictness);
            }
            MirInstr::Branch(_)
            | MirInstr::Return(_)
            | MirInstr::ConstVal(_, _)
            | MirInstr::ConstBytes(_, _)
            | MirInstr::SetDiscriminant(_, _, _) => {}
        }
        Ok(())
    }

    fn collect_strictness(&self) -> SResult<Vec<Strictness>> {
        let mut kills = PlaceStrictness::default();
        for k in self.kill.iter() {
            kills.collect(k);
        }
        let mut strictness = Vec::new();
        for (place, info) in self.fun.iter_places() {
            let overall_use = self
                .fixed
                .map
                .get(&place)
                .or_else(|| kills.map.get(&place))
                .filter(|x| x.always);
            let strict = if let Some(strict) = overall_use {
                strict.strictness
            } else if info.eval {
                Strictness::Strict
            } else {
                Strictness::Lazy
            };
            strictness.push(strict);
        }
        Ok(strictness)
    }

    pub fn run(&mut self) -> SResult<Vec<Strictness>> {
        while let Some(bb) = self.worklist.pop() {
            self.active.remove(&bb);
            let block = self.fun.bb(bb);
            let (mut out, fallible_out) = self.block_out(block);
            let mut kills = PlaceStrictness::default();
            for (i, ins) in block.ins.iter().rev().enumerate() {
                self.ins_refs(&mut out, ins)?;
                self.ins_kills(&mut kills, &mut out, ins);
                if i == 0
                    && let Some(fout) = &fallible_out
                {
                    out = out.combine(fout)
                }
            }
            let in_ = self.block_in[bb.as_index()].clone();
            //eprintln!("{}: {:?} -> {:?} (kill {:?})", bb, in_, out, kills);
            self.kill[bb.as_index()] = kills;
            if in_ != out || self.ran_before.insert(bb) {
                self.block_in[bb.as_index()] = out;
                for pred in &self.pred[bb.as_index()] {
                    if self.active.insert(*pred) {
                        self.worklist.push(*pred);
                    }
                }
            }
        }
        self.collect_strictness()
    }
}
