//! A checker for the safepoint spiller.
//!
//! This is translation validation, in the style of regalloc2's checker: given
//! a function before and after safepoint spilling, we abstractly interpret the
//! spilled function and check that it computes the same dataflow as the
//! original, and that no `[[stack_map]]` value is used after a safepoint
//! unless it was reloaded from a stack slot listed in that safepoint's stack
//! map.
//!
//! The spiller keeps every original instruction, block, and value, and only
//! adds `stack_addr`, `load`, and `store` instructions, plus landing blocks
//! (ending in a `jump`) on `try_call` edges. An *abstract value* is the
//! identity of a value in the original function. Each original instruction's
//! results are their own abstract values, a reload's result is the abstract
//! value held by the stack slot it loads from, and block parameters take the
//! abstract value of their incoming arguments (or are their own abstract value
//! when those disagree). Every original instruction must then receive the same
//! abstract values as its operands in the spilled function as it does in the
//! original function.
//!
//! Additionally, interpreting a safepoint invalidates every `[[stack_map]]`
//! SSA value, as well as every stack slot holding one that is not listed in
//! the safepoint's stack map, and using an invalidated value (or reloading
//! from an invalidated slot) is an error.
//!
//! Stack slot contents are tracked per `(slot, offset)`, through addresses
//! derived from `stack_addr` at statically known offsets. Memory not derived
//! from a stack slot is assumed not to alias any stack slot. Slots that the
//! spiller created or accessed must only be accessed in bounds at known
//! offsets, and their addresses must not escape, so nothing else can write
//! them.

use crate::entity::{EntityRef, EntitySet, SecondaryMap};
use crate::ir::{
    self, Block, BlockArg, Function, Inst, InstructionData, Opcode, StackSlot, Type, Value,
};
use crate::traversals::Dfs;
use crate::verifier::{VerifierError, VerifierErrors};
use alloc::collections::{BTreeMap, BTreeSet};
use alloc::format;
use alloc::string::{String, ToString};
use alloc::vec::Vec;

/// The identity of a value in the original function.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum AbstractValue {
    Value(Value),
    /// The `n`th return value of a `try_call`.
    TryCallRet(Inst, u32),
    /// The `n`th exception payload of a `try_call`.
    TryCallExn(Inst, u32),
}

/// The flat lattice over abstract values.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
enum Flat {
    /// Not yet computed.
    #[default]
    Bottom,
    Known(AbstractValue),
    /// Conflicting abstract values.
    Top,
}

impl Flat {
    fn join(self, other: Self) -> Self {
        match (self, other) {
            (Flat::Bottom, x) | (x, Flat::Bottom) => x,
            (Flat::Known(a), Flat::Known(b)) if a == b => self,
            _ => Flat::Top,
        }
    }

    fn le(self, other: Self) -> bool {
        self.join(other) == other
    }
}

/// Display an abstract value in an error message.
fn display_av(av: Flat) -> String {
    match av {
        Flat::Known(AbstractValue::Value(v)) => format!("{v}"),
        Flat::Known(AbstractValue::TryCallRet(inst, i)) => format!("ret{i} of {inst}"),
        Flat::Known(AbstractValue::TryCallExn(inst, i)) => format!("exn{i} of {inst}"),
        Flat::Bottom => String::from("undefined"),
        Flat::Top => String::from("unknown"),
    }
}

/// The abstract value of each value in a function.
#[derive(Default)]
struct AbstractValues(SecondaryMap<Value, Flat>);

impl AbstractValues {
    fn get(&self, func: &Function, v: Value) -> Flat {
        self.0[func.dfg.resolve_aliases(v)]
    }

    fn get_block_arg(&self, func: &Function, inst: Inst, arg: BlockArg) -> Flat {
        match arg {
            BlockArg::Value(v) => self.get(func, v),
            BlockArg::TryCallRet(i) => Flat::Known(AbstractValue::TryCallRet(inst, i)),
            BlockArg::TryCallExn(i) => Flat::Known(AbstractValue::TryCallExn(inst, i)),
        }
    }
}

/// Compute the abstract values of the original function.
///
/// Instruction results and entry block parameters are their own abstract
/// values. Other block parameters are solved for as in sparse conditional
/// constant propagation, with abstract values as the constants: a parameter
/// whose incoming arguments all have the same abstract value takes it, and is
/// otherwise its own abstract value. Only reachable blocks are considered.
///
/// The spilled function reuses these block parameters' abstract values, and
/// every edge's arguments are checked against the original's, so the checker
/// never rejects a correct spilling, whatever the assignment. A more precise
/// assignment only lets it catch more bugs.
fn original_abstract_values(func: &Function) -> AbstractValues {
    let mut avs = AbstractValues::default();
    avs.0.resize(func.dfg.num_values());

    let mut params = Vec::new();
    let mut incoming: SecondaryMap<Value, Vec<(Inst, BlockArg)>> = SecondaryMap::new();
    let mut rpo: Vec<Block> = Dfs::new().post_order_iter(func).collect();
    rpo.reverse();
    for block in &rpo {
        for param in func.dfg.block_params(*block) {
            if Some(*block) == func.layout.entry_block() {
                avs.0[*param] = Flat::Known(AbstractValue::Value(*param));
            } else {
                params.push(*param);
            }
        }
        for inst in func.layout.block_insts(*block) {
            for result in func.dfg.inst_results(inst) {
                avs.0[*result] = Flat::Known(AbstractValue::Value(*result));
            }
            for dest in func.dfg.insts[inst]
                .branch_destination(&func.dfg.jump_tables, &func.dfg.exception_tables)
            {
                let target = dest.block(&func.dfg.value_lists);
                for (arg, param) in dest
                    .args(&func.dfg.value_lists)
                    .zip(func.dfg.block_params(target))
                {
                    incoming[*param].push((inst, arg));
                }
            }
        }
    }

    // Conflicted parameters stay `Top`, rather than becoming their own abstract
    // values, until the fixed point is reached, keeping the transfer monotone.
    loop {
        let mut changed = false;
        for param in &params {
            let av = incoming[*param]
                .iter()
                .map(|(inst, arg)| avs.get_block_arg(func, *inst, *arg))
                .fold(Flat::Bottom, Flat::join);
            debug_assert!(avs.0[*param].le(av));
            if avs.0[*param] != av {
                avs.0[*param] = av;
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }

    for param in params {
        if !matches!(avs.0[param], Flat::Known(_)) {
            avs.0[param] = Flat::Known(AbstractValue::Value(param));
        }
    }
    avs
}

/// The abstract contents of a stack slot.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Slot {
    /// Incoming contents disagree, or the slot was clobbered.
    Conflict,
    Holds {
        av: Flat,
        ty: Type,
        stack_map: bool,
        /// Whether a safepoint has invalidated this slot's contents.
        valid: bool,
    },
}

impl Slot {
    fn join(self, other: Self) -> Self {
        match (self, other) {
            (
                Slot::Holds {
                    av: av1,
                    ty: ty1,
                    stack_map: sm1,
                    valid: valid1,
                },
                Slot::Holds {
                    av: av2,
                    ty: ty2,
                    stack_map: sm2,
                    valid: valid2,
                },
            ) if ty1 == ty2 && sm1 == sm2 => Slot::Holds {
                av: av1.join(av2),
                ty: ty1,
                stack_map: sm1,
                valid: valid1 && valid2,
            },
            _ => Slot::Conflict,
        }
    }
}

/// Where a value may point into the stack frame.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
enum Addr {
    /// Not derived from a stack slot.
    #[default]
    None,
    Exact(StackSlot, i64),
    /// Somewhere in one of these stack slots.
    Within(BTreeSet<StackSlot>),
}

impl Addr {
    fn slots(&self) -> impl Iterator<Item = StackSlot> + '_ {
        let (exact, within) = match self {
            Addr::None => (None, None),
            Addr::Exact(slot, _) => (Some(*slot), None),
            Addr::Within(slots) => (None, Some(slots.iter().copied())),
        };
        exact.into_iter().chain(within.into_iter().flatten())
    }

    fn join(&self, other: &Addr) -> Addr {
        match (self, other) {
            (Addr::None, x) | (x, Addr::None) => x.clone(),
            _ if self == other => self.clone(),
            _ => Addr::Within(self.slots().chain(other.slots()).collect()),
        }
    }

    fn offset(&self, delta: i64) -> Addr {
        match self {
            Addr::Exact(slot, offset) => match offset.checked_add(delta) {
                Some(offset) => Addr::Exact(*slot, offset),
                None => Addr::Within([*slot].into_iter().collect()),
            },
            _ => self.clone(),
        }
    }
}

/// The number of bytes that a load or store accesses.
fn access_size(opcode: Opcode, ty: Type) -> u32 {
    match opcode {
        Opcode::Istore8 | Opcode::Uload8 | Opcode::Sload8 => 1,
        Opcode::Istore16 | Opcode::Uload16 | Opcode::Sload16 => 2,
        Opcode::Istore32 | Opcode::Uload32 | Opcode::Sload32 => 4,
        Opcode::Uload8x8
        | Opcode::Sload8x8
        | Opcode::Uload16x4
        | Opcode::Sload16x4
        | Opcode::Uload32x2
        | Opcode::Sload32x2 => 8,
        _ => ty.bytes(),
    }
}

/// The abstract machine state at a program point in the spilled function.
#[derive(Clone, Default)]
struct State {
    /// `[[stack_map]]` values invalidated by a safepoint.
    invalid: EntitySet<Value>,
    /// The contents of each `(stack slot, offset)`. Absent entries are empty.
    slots: BTreeMap<(StackSlot, i64), Slot>,
}

impl PartialEq for State {
    fn eq(&self, other: &Self) -> bool {
        // Compare `invalid`'s elements, not its capacity.
        self.invalid.iter().eq(other.invalid.iter()) && self.slots == other.slots
    }
}

impl State {
    fn join(&mut self, other: &State) {
        self.invalid.extend(other.invalid.iter());
        for (key, slot) in self.slots.iter_mut() {
            *slot = match other.slots.get(key) {
                Some(other) => slot.join(*other),
                None => Slot::Conflict,
            };
        }
        for (key, _) in other.slots.iter() {
            self.slots.entry(*key).or_insert(Slot::Conflict);
        }
    }

    fn le(&self, other: &State) -> bool {
        let mut join = self.clone();
        join.join(other);
        join == *other
    }

    /// Write `contents` to `size` bytes at `addr`.
    fn write(&mut self, addr: &Addr, size: u32, contents: Slot) {
        match addr {
            Addr::None => {}
            Addr::Exact(slot, offset) => {
                let end = offset.saturating_add(i64::from(size));
                for ((_, other_offset), other) in
                    self.slots.range_mut((*slot, i64::MIN)..=(*slot, i64::MAX))
                {
                    if let Slot::Holds { ty, .. } = other {
                        let other_end = other_offset.saturating_add(i64::from(ty.bytes()));
                        if other_offset != offset && *other_offset < end && *offset < other_end {
                            *other = Slot::Conflict;
                        }
                    }
                }
                self.slots.insert((*slot, *offset), contents);
            }
            Addr::Within(slots) => {
                for slot in slots {
                    for (_, other) in self.slots.range_mut((*slot, i64::MIN)..=(*slot, i64::MAX)) {
                        *other = Slot::Conflict;
                    }
                }
            }
        }
    }
}

struct Checker<'a> {
    original: &'a Function,
    spilled: &'a Function,

    /// Abstract values in the original function.
    original_avs: AbstractValues,
    /// Abstract values in the spilled function.
    avs: AbstractValues,

    /// The original function's `[[stack_map]]` values, plus reloads with the
    /// `[[stack_map]]` attribute. Each reload's attribute is checked against
    /// the slot it reads.
    stack_map: EntitySet<Value>,

    /// Where each value of the spilled function may point into the stack.
    addrs: SecondaryMap<Value, Addr>,

    /// Stack slots that the spiller created or accessed. These may only be
    /// accessed in bounds, at known offsets, and their addresses must not
    /// escape.
    spill_slots: BTreeSet<StackSlot>,

    /// For each landing block the spiller inserted on a `try_call` edge, the
    /// `try_call` and the index of the edge's original destination.
    landing_blocks: SecondaryMap<Block, Option<(Inst, usize)>>,

    /// Reachable blocks of the spilled function in reverse post-order.
    rpo: Vec<Block>,
    preds: SecondaryMap<Block, Vec<Block>>,
    out_states: SecondaryMap<Block, Option<State>>,
}

/// Check that `spilled` is a correct spilling of `original`.
pub(crate) fn check(original: &Function, spilled: &Function) -> Result<(), VerifierErrors> {
    let mut checker = Checker::new(original, spilled);
    let mut errors = VerifierErrors::default();
    checker.check_structure(&mut errors);
    if errors.has_error() {
        return Err(errors);
    }
    checker.init();
    checker.check_stack_accesses(&mut errors);
    checker.run_to_fixed_point();
    checker.check_final(&mut errors);
    if errors.has_error() {
        log::debug!(
            "safepoint checker errors:\n{}",
            crate::print_errors::pretty_verifier_error(spilled, None, errors.clone())
        );
        Err(errors)
    } else {
        Ok(())
    }
}

impl<'a> Checker<'a> {
    fn new(original: &'a Function, spilled: &'a Function) -> Self {
        let mut rpo: Vec<Block> = Dfs::new().post_order_iter(spilled).collect();
        rpo.reverse();

        let mut preds: SecondaryMap<Block, Vec<Block>> = SecondaryMap::new();
        for block in &rpo {
            for succ in spilled.block_successors(*block) {
                if !preds[succ].contains(block) {
                    preds[succ].push(*block);
                }
            }
        }

        Checker {
            original,
            spilled,
            original_avs: original_abstract_values(original),
            avs: AbstractValues::default(),
            stack_map: EntitySet::new(),
            addrs: SecondaryMap::new(),
            spill_slots: BTreeSet::new(),
            landing_blocks: SecondaryMap::new(),
            rpo,
            preds,
            out_states: SecondaryMap::new(),
        }
    }

    fn init(&mut self) {
        self.init_stack_map_values();
        self.init_abstract_values();
        self.init_addrs();
        self.init_spill_slots();
    }

    /// Compute `self.stack_map`.
    fn init_stack_map_values(&mut self) {
        let func = self.spilled;
        self.stack_map = self.original.dfg.stack_map_values().clone();
        for block in &self.rpo {
            for inst in func.layout.block_insts(*block) {
                if self.is_reload(inst) {
                    let result = func.dfg.first_result(inst);
                    if func.dfg.needs_stack_map(result) {
                        self.stack_map.insert(result);
                    }
                }
            }
        }
    }

    /// Initialize the spilled function's abstract values, except for reloads,
    /// which depend on the abstract machine state and start at `Bottom`.
    ///
    /// Original block parameters take their abstract values from the original
    /// function, which is sound because every edge's arguments are checked
    /// against the original function's.
    fn init_abstract_values(&mut self) {
        let func = self.spilled;
        self.avs.0.resize(func.dfg.num_values());
        for block in &self.rpo {
            let params = func.dfg.block_params(*block);
            if let Some((try_call, i)) = self.landing_blocks[*block] {
                let dest = &func.dfg.insts[try_call]
                    .branch_destination(&func.dfg.jump_tables, &func.dfg.exception_tables)[i];
                for (arg, param) in dest.args(&func.dfg.value_lists).zip(params) {
                    self.avs.0[*param] = self.avs.get_block_arg(func, try_call, arg);
                }
            } else {
                for param in params {
                    self.avs.0[*param] = self.original_avs.0[*param];
                }
            }
            for inst in func.layout.block_insts(*block) {
                if !self.is_reload(inst) {
                    for result in func.dfg.inst_results(inst) {
                        self.avs.0[*result] = Flat::Known(AbstractValue::Value(*result));
                    }
                }
            }
        }
    }

    /// Compute `self.addrs`.
    fn init_addrs(&mut self) {
        let dfg = &self.spilled.dfg;
        loop {
            let mut changed = false;
            for block in &self.rpo {
                for inst in self.spilled.layout.block_insts(*block) {
                    let addr = self.addr_of_results(inst);
                    for result in dfg.inst_results(inst) {
                        debug_assert!(self.addrs[*result].join(&addr) == addr);
                        if self.addrs[*result] != addr {
                            self.addrs[*result] = addr.clone();
                            changed = true;
                        }
                    }
                    for dest in
                        dfg.insts[inst].branch_destination(&dfg.jump_tables, &dfg.exception_tables)
                    {
                        let target = dest.block(&dfg.value_lists);
                        for (arg, param) in
                            dest.args(&dfg.value_lists).zip(dfg.block_params(target))
                        {
                            if let Some(arg) = arg.as_value() {
                                let addr = self.addrs[*param].join(&self.addr(arg));
                                if self.addrs[*param] != addr {
                                    self.addrs[*param] = addr;
                                    changed = true;
                                }
                            }
                        }
                    }
                }
            }
            if !changed {
                return;
            }
        }
    }

    fn addr(&self, v: Value) -> Addr {
        self.addrs[self.spilled.dfg.resolve_aliases(v)].clone()
    }

    /// The constant value of `v`, if it is defined by an `iconst`.
    fn iconst(&self, v: Value) -> Option<i64> {
        let dfg = &self.spilled.dfg;
        let v = dfg.resolve_aliases(v);
        let InstructionData::UnaryImm {
            opcode: Opcode::Iconst,
            imm,
        } = dfg.insts[dfg.value_def(v).inst()?]
        else {
            return None;
        };
        let shift = 64 - dfg.value_type(v).bits();
        Some((imm.bits() << shift) >> shift)
    }

    /// Where the results of `inst` may point into the stack.
    fn addr_of_results(&self, inst: Inst) -> Addr {
        let data = &self.spilled.dfg.insts[inst];
        let opcode = data.opcode();
        match *data {
            InstructionData::StackAddr {
                stack_slot, offset, ..
            } => return Addr::Exact(stack_slot, i64::from(offset)),
            // Loaded values are not computed from their addresses.
            _ if opcode.can_load() || opcode.is_call() => return Addr::None,
            InstructionData::Binary {
                opcode: Opcode::Iadd,
                args: [x, y],
            } => {
                if let Some(c) = self.iconst(y) {
                    return self.addr(x).offset(c);
                }
                if let Some(c) = self.iconst(x) {
                    return self.addr(y).offset(c);
                }
            }
            InstructionData::Binary {
                opcode: Opcode::Isub,
                args: [x, y],
            } => {
                if let Some(c) = self.iconst(y).and_then(i64::checked_neg) {
                    return self.addr(x).offset(c);
                }
            }
            _ => {}
        }
        let slots: BTreeSet<StackSlot> = self
            .spilled
            .dfg
            .inst_args(inst)
            .iter()
            .flat_map(|v| self.addr(*v).slots().collect::<Vec<_>>())
            .collect();
        if slots.is_empty() {
            Addr::None
        } else {
            Addr::Within(slots)
        }
    }

    /// Compute `self.spill_slots`.
    fn init_spill_slots(&mut self) {
        let func = self.spilled;
        for (slot, _) in func.sized_stack_slots.iter() {
            if !self.original.sized_stack_slots.is_valid(slot) {
                self.spill_slots.insert(slot);
            }
        }
        for block in &self.rpo {
            for inst in func.layout.block_insts(*block) {
                if let Some(entries) = func.dfg.user_stack_map_entries(inst) {
                    self.spill_slots.extend(entries.iter().map(|e| e.slot));
                }
                if self.is_original_inst(inst) {
                    continue;
                }
                let touched = match func.dfg.insts[inst] {
                    InstructionData::StackAddr { stack_slot, .. } => Addr::Exact(stack_slot, 0),
                    InstructionData::Load { arg, .. } => self.addr(arg),
                    InstructionData::Store { args: [_, p], .. } => self.addr(p),
                    _ => Addr::None,
                };
                self.spill_slots.extend(touched.slots());
            }
        }
    }

    fn is_original_inst(&self, inst: Inst) -> bool {
        inst.index() < self.original.dfg.num_insts()
            && self.original.layout.inst_block(inst).is_some()
    }

    fn is_original_block(&self, block: Block) -> bool {
        block.index() < self.original.dfg.num_blocks()
            && self.original.layout.is_block_inserted(block)
    }

    fn is_reload(&self, inst: Inst) -> bool {
        !self.is_original_inst(inst) && self.spilled.dfg.insts[inst].opcode() == Opcode::Load
    }

    /// Check that every original instruction, block, and `[[stack_map]]`
    /// attribute is still in place, and compute `self.landing_blocks`.
    fn check_structure(&mut self, errors: &mut VerifierErrors) {
        let (orig, spilled) = (self.original, self.spilled);
        for block in orig.layout.blocks() {
            if !spilled.layout.is_block_inserted(block) {
                errors.report((block, format!("{block} was removed")));
                continue;
            }
            if orig.dfg.block_params(block) != spilled.dfg.block_params(block) {
                errors.report((block, format!("{block}'s parameters changed")));
            }
            for inst in orig.layout.block_insts(block) {
                if spilled.layout.inst_block(inst) != Some(block) {
                    errors.report((inst, format!("{inst} was moved or removed")));
                } else if orig.dfg.insts[inst].opcode() != spilled.dfg.insts[inst].opcode() {
                    errors.report((inst, format!("{inst}'s opcode changed")));
                }
            }
        }
        for v in orig.dfg.stack_map_values().iter() {
            if !spilled.dfg.needs_stack_map(v) {
                errors.report((
                    v,
                    format!("{v} no longer has the `[[stack_map]]` attribute"),
                ));
            }
        }

        for block in &self.rpo {
            for inst in spilled.layout.block_insts(*block) {
                if !self.is_original_inst(inst) {
                    continue;
                }
                for (i, dest) in spilled.dfg.insts[inst]
                    .branch_destination(&spilled.dfg.jump_tables, &spilled.dfg.exception_tables)
                    .iter()
                    .enumerate()
                {
                    let target = dest.block(&spilled.dfg.value_lists);
                    if self.is_original_block(target) {
                        continue;
                    }
                    if self.landing_blocks[target].is_some() {
                        errors.report((
                            inst,
                            format!("landing block {target} is the target of more than one edge"),
                        ));
                    }
                    self.landing_blocks[target] = Some((inst, i));
                }
            }
        }
        for block in &self.rpo {
            if self.landing_blocks[*block].is_some() && self.preds[*block].len() != 1 {
                errors.report((
                    *block,
                    format!("landing block {block} has more than one predecessor"),
                ));
            }
        }
    }

    /// Check that spill slots are only accessed in bounds and at known offsets,
    /// that their addresses do not escape, and that the spiller's own loads and
    /// stores are at known stack slot offsets.
    fn check_stack_accesses(&self, errors: &mut VerifierErrors) {
        let func = self.spilled;
        let dfg = &func.dfg;
        for block in &self.rpo {
            for inst in func.layout.block_insts(*block) {
                let inserted = !self.is_original_inst(inst);
                let mut report = |msg: String| {
                    errors.report(VerifierError {
                        location: inst.into(),
                        context: Some(dfg.display_inst(inst).to_string()),
                        message: msg,
                    });
                };
                let data = &dfg.insts[inst];
                let opcode = data.opcode();
                let mut escapes: Vec<Value> = Vec::new();
                match *data {
                    InstructionData::Load { arg, offset, .. } => {
                        let size = access_size(opcode, dfg.ctrl_typevar(inst));
                        let addr = self.addr(arg).offset(i64::from(offset));
                        self.check_access(&addr, size, inserted, &mut report);
                    }
                    InstructionData::LoadNoOffset { arg, .. } => {
                        let size = access_size(opcode, dfg.ctrl_typevar(inst));
                        self.check_access(&self.addr(arg), size, inserted, &mut report);
                    }
                    InstructionData::Store {
                        args: [x, p],
                        offset,
                        ..
                    } => {
                        let size = access_size(opcode, dfg.value_type(x));
                        let addr = self.addr(p).offset(i64::from(offset));
                        self.check_access(&addr, size, inserted, &mut report);
                        escapes.push(x);
                    }
                    InstructionData::StoreNoOffset { args: [x, p], .. } => {
                        let size = dfg.value_type(x).bytes();
                        self.check_access(&self.addr(p), size, inserted, &mut report);
                        escapes.push(x);
                    }
                    InstructionData::AtomicRmw { args: [p, x], .. } => {
                        let size = dfg.value_type(x).bytes();
                        self.check_access(&self.addr(p), size, inserted, &mut report);
                        escapes.push(x);
                    }
                    InstructionData::AtomicCas {
                        args: [p, e, r], ..
                    } => {
                        let size = dfg.value_type(e).bytes();
                        self.check_access(&self.addr(p), size, inserted, &mut report);
                        escapes.extend([e, r]);
                    }
                    _ if opcode.is_call()
                        || opcode.is_return()
                        || opcode.can_store()
                        || opcode.other_side_effects() =>
                    {
                        escapes.extend(dfg.inst_args(inst));
                        if let Some(et) = data.exception_table() {
                            escapes.extend(dfg.exception_tables[et].contexts());
                        }
                    }
                    _ => {}
                }
                for v in escapes {
                    if self.addr(v).slots().any(|s| self.spill_slots.contains(&s)) {
                        report(format!("the address of a spill slot escapes via {v}"));
                    }
                }

                for entry in dfg.user_stack_map_entries(inst).unwrap_or_default() {
                    let addr = Addr::Exact(entry.slot, i64::from(entry.offset));
                    self.check_access(&addr, entry.ty.bytes(), false, &mut report);
                }
            }
        }
    }

    /// Check an access of `size` bytes at `addr`. Accesses by the spiller's own
    /// instructions must be at known stack slot offsets.
    fn check_access(
        &self,
        addr: &Addr,
        size: u32,
        inserted: bool,
        report: &mut impl FnMut(String),
    ) {
        match addr {
            Addr::Exact(slot, offset) if self.spill_slots.contains(slot) => {
                let slot_size = i64::from(self.spilled.sized_stack_slots[*slot].size);
                let end = offset.checked_add(i64::from(size));
                if *offset < 0 || end.is_none_or(|end| end > slot_size) {
                    report(format!(
                        "{size}-byte access at {slot}+{offset} is out of bounds of the spill slot"
                    ));
                }
            }
            Addr::Exact(..) => {}
            Addr::Within(slots)
                if inserted || slots.iter().any(|s| self.spill_slots.contains(s)) =>
            {
                report(String::from(
                    "access to a spill slot at an offset that is not statically known",
                ));
            }
            Addr::Within(_) => {}
            Addr::None if inserted => {
                report(String::from(
                    "spiller-inserted access is not through a stack slot address",
                ));
            }
            Addr::None => {}
        }
    }

    /// The join of `block`'s predecessors' out-states.
    fn in_state(&self, block: Block) -> State {
        let mut state: Option<State> = None;
        for pred in &self.preds[block] {
            if let Some(out) = &self.out_states[*pred] {
                match &mut state {
                    None => state = Some(out.clone()),
                    Some(state) => state.join(out),
                }
            }
        }
        state.unwrap_or_default()
    }

    fn run_to_fixed_point(&mut self) {
        loop {
            let mut changed = false;
            for i in 0..self.rpo.len() {
                let block = self.rpo[i];
                let mut state = self.in_state(block);
                changed |= self.interpret_block(block, &mut state, None);
                if self.out_states[block].as_ref() != Some(&state) {
                    debug_assert!(
                        self.out_states[block]
                            .as_ref()
                            .is_none_or(|old| old.le(&state))
                    );
                    self.out_states[block] = Some(state);
                    changed = true;
                }
            }
            if !changed {
                return;
            }
        }
    }

    fn check_final(&mut self, errors: &mut VerifierErrors) {
        for i in 0..self.rpo.len() {
            let block = self.rpo[i];
            let mut state = self.in_state(block);
            let changed = self.interpret_block(block, &mut state, Some(errors));
            debug_assert!(!changed, "should have reached a fixed point");
        }
    }

    /// Abstractly interpret `block`, starting from `state`.
    ///
    /// Errors are only reported when `errors` is given, which is after reaching
    /// a fixed point. Returns whether any abstract value changed.
    fn interpret_block(
        &mut self,
        block: Block,
        state: &mut State,
        mut errors: Option<&mut VerifierErrors>,
    ) -> bool {
        let mut changed = false;
        for param in self.spilled.dfg.block_params(block) {
            state.invalid.remove(*param);
        }
        for inst in self.spilled.layout.block_insts(block) {
            changed |= self.interpret_inst(inst, state, errors.as_deref_mut());
        }
        changed
    }

    fn interpret_inst(
        &mut self,
        inst: Inst,
        state: &mut State,
        mut errors: Option<&mut VerifierErrors>,
    ) -> bool {
        let func = self.spilled;
        let dfg = &func.dfg;
        let data = &dfg.insts[inst];
        let opcode = data.opcode();
        let is_original = self.is_original_inst(inst);
        let mut changed = false;

        let mut report = |msg: String| {
            if let Some(errors) = errors.as_deref_mut() {
                errors.report(VerifierError {
                    location: inst.into(),
                    context: Some(dfg.display_inst(inst).to_string()),
                    message: msg,
                });
            }
        };

        // Uses before the instruction executes.
        let contexts = data
            .exception_table()
            .into_iter()
            .flat_map(|et| dfg.exception_tables[et].contexts());
        for v in dfg.inst_args(inst).iter().copied().chain(contexts) {
            self.check_use(state, v, &mut report);
        }

        if is_original {
            self.check_original_operands(inst, &mut report);
        } else {
            let allowed = match opcode {
                Opcode::StackAddr | Opcode::Load | Opcode::Store => true,
                Opcode::Jump => {
                    self.landing_blocks[func.layout.inst_block(inst).unwrap()].is_some()
                }
                _ => false,
            };
            if !allowed {
                report(format!(
                    "unexpected `{opcode}` inserted by the safepoint spiller"
                ));
            }
        }

        // Memory accesses to stack slots.
        let holds = |x: Value| {
            let x = dfg.resolve_aliases(x);
            Slot::Holds {
                av: self.avs.get(func, x),
                ty: dfg.value_type(x),
                stack_map: self.stack_map.contains(x),
                valid: !state.invalid.contains(x),
            }
        };
        match *data {
            InstructionData::Store {
                args: [x, p],
                offset,
                ..
            } => {
                let addr = self.addr(p).offset(i64::from(offset));
                let size = access_size(opcode, dfg.value_type(x));
                let contents = if opcode == Opcode::Store {
                    holds(x)
                } else {
                    Slot::Conflict
                };
                state.write(&addr, size, contents);
            }
            InstructionData::StoreNoOffset { args: [x, p], .. }
            | InstructionData::AtomicRmw { args: [p, x], .. }
            | InstructionData::AtomicCas {
                args: [p, x, _], ..
            } => {
                state.write(&self.addr(p), dfg.value_type(x).bytes(), Slot::Conflict);
            }
            InstructionData::Load { arg: p, offset, .. } if !is_original => {
                let result = dfg.first_result(inst);
                let ty = dfg.value_type(result);
                let key = match self.addr(p).offset(i64::from(offset)) {
                    Addr::Exact(slot, offset) => Some((slot, offset)),
                    _ => None,
                };
                let av = match key.and_then(|key| state.slots.get(&key).map(|s| (key, s))) {
                    Some((
                        (slot, offset),
                        Slot::Holds {
                            av,
                            ty: slot_ty,
                            stack_map,
                            valid,
                        },
                    )) => {
                        if !valid {
                            report(format!(
                                "reload from {slot}+{offset} after a safepoint whose stack map \
                                 did not include it"
                            ));
                        }
                        if *slot_ty != ty {
                            report(format!(
                                "reload of type {ty} from a stack slot holding a {slot_ty}"
                            ));
                        }
                        if *stack_map != dfg.needs_stack_map(result) {
                            report(if *stack_map {
                                format!(
                                    "reload {result} of a `[[stack_map]]` value does not have the \
                                     `[[stack_map]]` attribute"
                                )
                            } else {
                                format!(
                                    "reload {result} of a non-`[[stack_map]]` value has the \
                                     `[[stack_map]]` attribute"
                                )
                            });
                        }
                        *av
                    }
                    Some(((slot, offset), Slot::Conflict)) => {
                        report(format!(
                            "reload from {slot}+{offset}, whose contents are unknown"
                        ));
                        Flat::Top
                    }
                    None => {
                        report(String::from(
                            "reload from an empty or untracked stack location",
                        ));
                        Flat::Top
                    }
                };
                debug_assert!(self.avs.0[result].le(av));
                changed |= self.avs.0[result] != av;
                self.avs.0[result] = av;
            }
            _ => {}
        }

        if opcode.is_safepoint() {
            self.interpret_safepoint(inst, state, &mut report);
        }

        // Results are defined after the instruction executes.
        for result in dfg.inst_results(inst) {
            state.invalid.remove(*result);
        }

        // Block-call arguments are used after the instruction executes, which
        // matters for `try_call`.
        for dest in data.branch_destination(&dfg.jump_tables, &dfg.exception_tables) {
            for arg in dest.args(&dfg.value_lists) {
                if let Some(v) = arg.as_value() {
                    self.check_use(state, v, &mut report);
                }
            }
        }
        if is_original {
            self.check_original_block_calls(inst, &mut report);
        } else if opcode == Opcode::Jump {
            self.check_landing_jump(inst, &mut report);
        }
        changed
    }

    /// Check that `v` is not an invalidated `[[stack_map]]` value.
    fn check_use(&self, state: &State, v: Value, report: &mut impl FnMut(String)) {
        let v = self.spilled.dfg.resolve_aliases(v);
        if self.stack_map.contains(v) && state.invalid.contains(v) {
            report(format!(
                "use of `[[stack_map]]` value {v} after a safepoint without reloading it"
            ));
        }
    }

    /// Check that an original instruction's non-block-call operands have the
    /// same abstract values as in the original function.
    fn check_original_operands(&self, inst: Inst, report: &mut impl FnMut(String)) {
        let (orig, spilled) = (self.original, self.spilled);
        let operands = |func: &'a Function| -> Vec<Value> {
            let data = &func.dfg.insts[inst];
            func.dfg
                .inst_args(inst)
                .iter()
                .copied()
                .chain(
                    data.exception_table()
                        .into_iter()
                        .flat_map(|et| func.dfg.exception_tables[et].contexts()),
                )
                .collect()
        };
        let orig_operands = operands(orig);
        let spilled_operands = operands(spilled);
        if orig_operands.len() != spilled_operands.len() {
            report(format!("{inst}'s number of operands changed"));
            return;
        }
        for (i, (o, s)) in orig_operands.iter().zip(&spilled_operands).enumerate() {
            let expected = self.original_avs.get(orig, *o);
            let actual = self.avs.get(spilled, *s);
            if !abstract_values_match(expected, actual) {
                report(format!(
                    "operand {i} ({s}) has abstract value {}, expected {}",
                    display_av(actual),
                    display_av(expected)
                ));
            }
        }
    }

    /// Check that an original instruction's block calls pass the same abstract
    /// values to the same blocks as in the original function, possibly via a
    /// landing block.
    fn check_original_block_calls(&self, inst: Inst, report: &mut impl FnMut(String)) {
        let (orig, spilled) = (self.original, self.spilled);
        let orig_dests = orig.dfg.insts[inst]
            .branch_destination(&orig.dfg.jump_tables, &orig.dfg.exception_tables);
        let spilled_dests = spilled.dfg.insts[inst]
            .branch_destination(&spilled.dfg.jump_tables, &spilled.dfg.exception_tables);
        if orig_dests.len() != spilled_dests.len() {
            report(format!("{inst}'s number of branch destinations changed"));
            return;
        }
        for (orig_dest, spilled_dest) in orig_dests.iter().zip(spilled_dests) {
            let orig_target = orig_dest.block(&orig.dfg.value_lists);
            let spilled_target = spilled_dest.block(&spilled.dfg.value_lists);
            if spilled_target == orig_target {
                self.check_block_call_args(inst, inst, orig_dest, spilled_dest, report);
            } else if self.landing_blocks[spilled_target].is_none() {
                report(format!(
                    "branch to {spilled_target}, expected a branch to {orig_target}"
                ));
            }
            // Otherwise, `check_landing_jump` checks the landing block's
            // `jump` to the original target.
        }
    }

    /// Check a landing block's `jump` against the original `try_call` edge.
    fn check_landing_jump(&self, inst: Inst, report: &mut impl FnMut(String)) {
        let (orig, spilled) = (self.original, self.spilled);
        let block = spilled.layout.inst_block(inst).unwrap();
        let Some((try_call, i)) = self.landing_blocks[block] else {
            report(String::from("`jump` inserted outside of a landing block"));
            return;
        };
        if spilled.layout.last_inst(block) != Some(inst) {
            report(format!("landing block {block} has more than one `jump`"));
            return;
        }
        let orig_dest = &orig.dfg.insts[try_call]
            .branch_destination(&orig.dfg.jump_tables, &orig.dfg.exception_tables)[i];
        let spilled_dest = &spilled.dfg.insts[inst]
            .branch_destination(&spilled.dfg.jump_tables, &spilled.dfg.exception_tables)[0];
        let orig_target = orig_dest.block(&orig.dfg.value_lists);
        let spilled_target = spilled_dest.block(&spilled.dfg.value_lists);
        if orig_target != spilled_target {
            report(format!(
                "landing block jumps to {spilled_target}, expected {orig_target}"
            ));
            return;
        }
        self.check_block_call_args(try_call, inst, orig_dest, spilled_dest, report);
    }

    fn check_block_call_args(
        &self,
        orig_inst: Inst,
        spilled_inst: Inst,
        orig_dest: &ir::BlockCall,
        spilled_dest: &ir::BlockCall,
        report: &mut impl FnMut(String),
    ) {
        let (orig, spilled) = (self.original, self.spilled);
        let orig_args: Vec<_> = orig_dest.args(&orig.dfg.value_lists).collect();
        let spilled_args: Vec<_> = spilled_dest.args(&spilled.dfg.value_lists).collect();
        if orig_args.len() != spilled_args.len() {
            report(String::from("number of block-call arguments changed"));
            return;
        }
        for (i, (o, s)) in orig_args.iter().zip(&spilled_args).enumerate() {
            let expected = self.original_avs.get_block_arg(orig, orig_inst, *o);
            let actual = self.avs.get_block_arg(spilled, spilled_inst, *s);
            if !abstract_values_match(expected, actual) {
                report(format!(
                    "block-call argument {i} ({s}) has abstract value {}, expected {}",
                    display_av(actual),
                    display_av(expected)
                ));
            }
        }
    }

    fn interpret_safepoint(&self, inst: Inst, state: &mut State, report: &mut impl FnMut(String)) {
        let entries = self
            .spilled
            .dfg
            .user_stack_map_entries(inst)
            .unwrap_or_default();
        let mut listed = BTreeSet::new();
        for entry in entries {
            let key = (entry.slot, i64::from(entry.offset));
            match state.slots.get(&key) {
                Some(Slot::Holds {
                    ty,
                    stack_map: true,
                    valid: true,
                    ..
                }) if *ty == entry.ty => {}
                _ => report(format!(
                    "stack map entry `{} @ {}+{}` does not hold a valid `[[stack_map]]` value \
                     of that type",
                    entry.ty, entry.slot, entry.offset
                )),
            }
            listed.insert(key);
        }

        // The collector may move objects, updating only the GC roots it knows
        // about.
        for (key, slot) in state.slots.iter_mut() {
            if let Slot::Holds {
                stack_map: true,
                valid,
                ..
            } = slot
            {
                if !listed.contains(key) {
                    *valid = false;
                }
            }
        }
        state.invalid.extend(self.stack_map.iter());
    }
}

fn abstract_values_match(expected: Flat, actual: Flat) -> bool {
    matches!(expected, Flat::Known(_)) && expected == actual
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cursor::{Cursor, FuncCursor};
    use crate::ir::{
        AbiParam, ExtFuncData, ExternalName, FuncRef, InstBuilder, Signature, UserExternalName,
        UserFuncName, types::I64,
    };
    use crate::isa::CallConv;
    use crate::safepoints::SafepointSpiller;

    struct Sample {
        func: Function,
        alloc: FuncRef,
        consume: FuncRef,
        v0: Value,
    }

    fn import(func: &mut Function, params: &[ir::Type], returns: &[ir::Type]) -> FuncRef {
        let mut sig = Signature::new(CallConv::SystemV);
        sig.params
            .extend(params.iter().map(|ty| AbiParam::new(*ty)));
        sig.returns
            .extend(returns.iter().map(|ty| AbiParam::new(*ty)));
        let signature = func.import_signature(sig);
        let index = u32::try_from(func.dfg.ext_funcs.len()).unwrap();
        let name = func.declare_imported_user_function(UserExternalName {
            namespace: 0,
            index,
        });
        func.import_function(ExtFuncData {
            name: ExternalName::user(name),
            signature,
            colocated: true,
            patchable: false,
        })
    }

    /// Build:
    ///
    /// ```text
    /// block0:
    ///     v0 [[stack_map]] = call alloc()
    ///     v1 [[stack_map]] = call alloc()
    ///     call consume(v0)
    ///     jump block1(v0, v1)
    ///
    /// block1(v2 [[stack_map]]: i64, v3 [[stack_map]]: i64):
    ///     call consume(v3)
    ///     call consume2(v2, v3)
    ///     return
    /// ```
    fn sample() -> Sample {
        let mut func = Function::with_name_signature(
            UserFuncName::testcase("sample"),
            Signature::new(CallConv::SystemV),
        );
        let alloc = import(&mut func, &[], &[I64]);
        let consume = import(&mut func, &[I64], &[]);
        let consume2 = import(&mut func, &[I64, I64], &[]);

        let block0 = func.dfg.make_block();
        let block1 = func.dfg.make_block();
        let v2 = func.dfg.append_block_param(block1, I64);
        let v3 = func.dfg.append_block_param(block1, I64);
        func.dfg.set_needs_stack_map(v2);
        func.dfg.set_needs_stack_map(v3);

        let mut pos = FuncCursor::new(&mut func);
        pos.insert_block(block0);
        let call = pos.ins().call(alloc, &[]);
        let v0 = pos.func.dfg.first_result(call);
        let call = pos.ins().call(alloc, &[]);
        let v1 = pos.func.dfg.first_result(call);
        pos.ins().call(consume, &[v0]);
        pos.ins().jump(block1, &[v0.into(), v1.into()]);

        pos.insert_block(block1);
        pos.ins().call(consume, &[v3]);
        pos.ins().call(consume2, &[v2, v3]);
        pos.ins().return_(&[]);

        func.dfg.set_needs_stack_map(v0);
        func.dfg.set_needs_stack_map(v1);

        Sample {
            func,
            alloc,
            consume,
            v0,
        }
    }

    /// Spill `sample`, returning the original and spilled functions.
    fn spill(sample: &Sample) -> (Function, Function) {
        let original = sample.func.clone();
        let mut spilled = sample.func.clone();
        SafepointSpiller::default().run(&mut spilled, ir::types::I64, None);
        check(&original, &spilled).expect("the unmodified spilling should check");
        (original, spilled)
    }

    fn insts(func: &Function) -> Vec<Inst> {
        func.layout
            .blocks()
            .flat_map(|b| func.layout.block_insts(b))
            .collect()
    }

    fn calls_to(func: &Function, callee: FuncRef) -> Vec<Inst> {
        insts(func)
            .into_iter()
            .filter(|inst| {
                matches!(
                    func.dfg.insts[*inst],
                    InstructionData::Call { func_ref, .. } if func_ref == callee
                )
            })
            .collect()
    }

    fn insts_with_opcode(func: &Function, opcode: Opcode) -> Vec<Inst> {
        insts(func)
            .into_iter()
            .filter(|inst| func.dfg.insts[*inst].opcode() == opcode)
            .collect()
    }

    fn assert_check_fails(original: &Function, spilled: &Function, msg: &str) {
        let errors = check(original, spilled).expect_err("checker should reject this");
        assert!(
            errors.0.iter().any(|e| e.message.contains(msg)),
            "expected an error containing {msg:?}, got: {errors}\n{}",
            spilled.display()
        );
    }

    #[test]
    fn unmodified() {
        spill(&sample());
    }

    #[test]
    fn remove_stack_map_entry() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let second_alloc = calls_to(&spilled, sample.alloc)[1];
        assert!(spilled.dfg.user_stack_map_entries(second_alloc).is_some());
        spilled.dfg.take_user_stack_map_entries(second_alloc);
        assert_check_fails(
            &original,
            &spilled,
            "after a safepoint whose stack map did not include it",
        );
    }

    #[test]
    fn reload_from_wrong_slot() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let slots: Vec<StackSlot> = spilled.sized_stack_slots.keys().collect();
        assert_eq!(slots.len(), 2);
        let load = insts_with_opcode(&spilled, Opcode::Load)[0];
        let addr = spilled.dfg.inst_args(load)[0];
        let addr_inst = spilled.dfg.value_def(addr).unwrap_inst();
        let InstructionData::StackAddr { stack_slot, .. } = &mut spilled.dfg.insts[addr_inst]
        else {
            panic!("reloads should load from a `stack_addr`");
        };
        *stack_slot = if *stack_slot == slots[0] {
            slots[1]
        } else {
            slots[0]
        };
        assert_check_fails(&original, &spilled, "has abstract value");
    }

    #[test]
    fn drop_spill_store() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let store = insts_with_opcode(&spilled, Opcode::Store)[0];
        spilled.layout.remove_inst(store);
        assert_check_fails(
            &original,
            &spilled,
            "does not hold a valid `[[stack_map]]` value",
        );
    }

    #[test]
    fn use_stale_value_instead_of_reload() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let consume = calls_to(&spilled, sample.consume)[0];
        spilled.dfg.inst_args_mut(consume)[0] = sample.v0;
        assert_check_fails(
            &original,
            &spilled,
            "after a safepoint without reloading it",
        );
    }

    #[test]
    fn swap_block_call_args() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let jump = insts_with_opcode(&spilled, Opcode::Jump)[0];
        let mut args: Vec<Value> = spilled.dfg.inst_values(jump).collect();
        assert_eq!(args.len(), 2);
        args.reverse();
        spilled.dfg.overwrite_inst_values(jump, args.into_iter());
        assert_check_fails(&original, &spilled, "block-call argument 0");
    }

    #[test]
    fn reload_before_safepoint() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        // Hoist `consume(v0)`'s reload above the preceding safepoint.
        let consume = calls_to(&spilled, sample.consume)[0];
        let reload = spilled
            .dfg
            .value_def(spilled.dfg.inst_args(consume)[0])
            .unwrap_inst();
        let addr = spilled
            .dfg
            .value_def(spilled.dfg.inst_args(reload)[0])
            .unwrap_inst();
        let second_alloc = calls_to(&spilled, sample.alloc)[1];
        for inst in [addr, reload] {
            spilled.layout.remove_inst(inst);
            spilled.layout.insert_inst(inst, second_alloc);
        }
        assert_check_fails(
            &original,
            &spilled,
            "after a safepoint without reloading it",
        );
    }

    #[test]
    fn reload_without_attr() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        // Redirect `consume(v0)` to an equivalent reload without the attribute.
        let consume = calls_to(&spilled, sample.consume)[0];
        let reload = spilled
            .dfg
            .value_def(spilled.dfg.inst_args(consume)[0])
            .unwrap_inst();
        let addr = spilled.dfg.inst_args(reload)[0];
        let mut pos = FuncCursor::new(&mut spilled).at_inst(consume);
        let without_attr = pos.ins().load(I64, ir::MemFlagsData::trusted(), addr, 0);
        spilled.dfg.inst_args_mut(consume)[0] = without_attr;
        assert_check_fails(
            &original,
            &spilled,
            "does not have the `[[stack_map]]` attribute",
        );
    }

    #[test]
    fn inexact_store_into_spill_slot() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let store = insts_with_opcode(&spilled, Opcode::Store)[0];
        let [x, p] = spilled.dfg.inst_args(store) else {
            panic!("`store` has two operands");
        };
        let (x, p) = (*x, *p);
        let mut pos = FuncCursor::new(&mut spilled).after_inst(store);
        let unknown = pos.ins().iadd(p, x);
        pos.ins().store(ir::MemFlagsData::trusted(), x, unknown, 0);
        assert_check_fails(&original, &spilled, "not statically known");
    }

    #[test]
    fn overlapping_store() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        // Overwrite the upper half of a spilled `i64`.
        let store = insts_with_opcode(&spilled, Opcode::Store)[0];
        let [x, p] = spilled.dfg.inst_args(store) else {
            panic!("`store` has two operands");
        };
        let (x, p) = (*x, *p);
        let mut pos = FuncCursor::new(&mut spilled).after_inst(store);
        pos.ins().istore32(ir::MemFlagsData::trusted(), x, p, 4);
        assert_check_fails(&original, &spilled, "whose contents are unknown");
    }

    #[test]
    fn spill_slot_address_escapes() {
        let sample = sample();
        let (original, mut spilled) = spill(&sample);
        let store = insts_with_opcode(&spilled, Opcode::Store)[0];
        let p = spilled.dfg.inst_args(store)[1];
        let mut pos = FuncCursor::new(&mut spilled).after_inst(store);
        pos.ins().call(sample.consume, &[p]);
        assert_check_fails(&original, &spilled, "the address of a spill slot escapes");
    }

    #[test]
    fn landing_block_shared_by_two_edges() {
        // block0:
        //     v0 [[stack_map]] = call alloc()
        //     try_call alloc(), block1(ret0, v0), [ default: block2(exn0, v0) ]
        //
        // block1(v1: i64, v2 [[stack_map]]: i64):
        //     return
        //
        // block2(v3: i64, v4 [[stack_map]]: i64):
        //     return
        let mut func = Function::with_name_signature(
            UserFuncName::testcase("try_call"),
            Signature::new(CallConv::SystemV),
        );
        let alloc = import(&mut func, &[], &[I64]);
        let sig = func.dfg.ext_funcs[alloc].signature;
        let block0 = func.dfg.make_block();
        let block1 = func.dfg.make_block();
        let block2 = func.dfg.make_block();
        for block in [block1, block2] {
            func.dfg.append_block_param(block, I64);
            let v = func.dfg.append_block_param(block, I64);
            func.dfg.set_needs_stack_map(v);
        }

        let mut pos = FuncCursor::new(&mut func);
        pos.insert_block(block0);
        let call = pos.ins().call(alloc, &[]);
        let v0 = pos.func.dfg.first_result(call);
        pos.func.dfg.set_needs_stack_map(v0);
        let pool = &mut pos.func.dfg.value_lists;
        let normal = ir::BlockCall::new(block1, [BlockArg::TryCallRet(0), v0.into()], pool);
        let exn = ir::BlockCall::new(block2, [BlockArg::TryCallExn(0), v0.into()], pool);
        let table = pos
            .func
            .dfg
            .exception_tables
            .push(ir::ExceptionTableData::new(
                sig,
                normal,
                [ir::ExceptionTableItem::Default(exn)],
            ));
        let try_call = pos.ins().try_call(alloc, &[], table);
        for block in [block1, block2] {
            pos.insert_block(block);
            pos.ins().return_(&[]);
        }

        let original = func.clone();
        let mut spilled = func;
        SafepointSpiller::default().run(&mut spilled, I64, None);
        check(&original, &spilled).expect("the unmodified spilling should check");

        // Send normal returns to the exception edge's landing block.
        let dests = spilled.dfg.insts[try_call]
            .branch_destination(&spilled.dfg.jump_tables, &spilled.dfg.exception_tables);
        let exn_landing = dests[1].block(&spilled.dfg.value_lists);
        assert!(!original.layout.is_block_inserted(exn_landing));
        let pool = &mut spilled.dfg.value_lists;
        let merged = ir::BlockCall::new(exn_landing, [BlockArg::TryCallRet(0)], pool);
        let dfg = &mut spilled.dfg;
        dfg.insts[try_call]
            .branch_destination_mut(&mut dfg.jump_tables, &mut dfg.exception_tables)[0] = merged;
        assert_check_fails(&original, &spilled, "target of more than one edge");
    }
}
