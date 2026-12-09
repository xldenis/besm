use crate::float::*;
use bit_field::BitField;
use log::{debug, warn};
use std::hash::Hasher;

mod ds;
pub mod instruction;
pub mod mag;
use crate::vm::mag::*;

pub struct VM<'a> {
    pub memory: &'a mut Memory<'a>,
    local_ic: u16,
    global_ic: u16,
    pub active_ic: ActiveIC,
    pub stopped: bool,
    pub mag_system: MagSystem<'a>,
    /// Low half of the last ×а product, picked up by the ×б that must follow it.
    mult_low: Option<Float>,
}

#[derive(Clone)]
pub struct VMState {
    is: [u64; 1023],
    drives: [MagDrive; 5],
    tapes: [MagTape; 4],
    local_ic: u16,
    global_ic: u16,
    active_ic: ActiveIC,
    stopped: bool,
}

pub struct Memory<'a> {
    is: &'a mut [u64; 1023],
    ds: &'a [u64; 384],
}

#[allow(dead_code)]
#[derive(Debug, Clone, Copy)]
pub struct MemoryWrite {
    pub address: u16,
    pub old_value: u64,
    pub new_value: u64,
}

#[derive(Debug)]
pub struct StepResult {
    pub instruction: Instruction,
    pub write: Option<MemoryWrite>,
    pub printer_output: Option<String>,
    pub drum_transfer: Option<DriveOperation>,
}

impl<'a> Memory<'a> {
    pub fn new(is: &'a mut [u64; 1023]) -> Memory<'a> {
        Memory { is: is, ds: &ds::DS }
    }

    // This method leaks memory! I haven't figured out the right api for this yet :/
    pub fn new_with_bootloader(is: &'a mut [u64; 1023], boot: &'a [u64; 9], control_panel: u64) -> Memory<'a> {
        let ds = Box::leak(Box::new(ds::DS));
        ds[..9].copy_from_slice(&boot[..]);
        // DS 1100: control-panel cell
        ds[1280 - 1025] = control_panel;
        Memory { is: is, ds: ds }
    }

    pub fn get(&self, ix: u16) -> Result<u64, VMError> {
        if ix == 0 {
            Ok(0)
        } else if ix <= 1023 {
            Ok(self.is[(ix - 1) as usize])
        } else if ix == 1024 {
            Ok(1024)
        } else if 1024 < ix && ix <= 1408 {
            // The DS annoyingly starts on address 1025 not 1024 :rage:
            Ok(self.ds[(ix - 1023 - 1 - 1) as usize]) // We want address 1025 to map to index 0
        } else {
            Err(VMError::OutOfBounds {})
        }
    }

    pub fn get_mut(&mut self, ix: u16) -> Result<&mut u64, VMError> {
        if ix <= 1023 { Ok(&mut self.is[(ix - 1) as usize]) } else { Err(VMError::OutOfBounds {}) }
    }

    fn set(&mut self, ix: u16, val: u64) -> Result<u64, VMError> {
        if ix == 0 {
            // Writes to cell 0000 are discarded (p. 66)
            return Ok(0);
        } else if ix <= 1023 {
            let old_value = self.is[(ix - 1) as usize];
            self.is[(ix - 1) as usize].set_bits(0..39, val.get_bits(0..39));
            Ok(old_value)
        } else {
            panic!("can't assign to DS")
        }
    }

    fn iter_mut(&mut self) -> slice::IterMut<'_, u64> {
        self.is.iter_mut()
    }

    /// Hash the IS so that we can determine whether we're stuck in a loop
    pub fn hash(&self) -> u64 {
        let mut s = DefaultHasher::new();
        self.is.hash(&mut s);
        s.finish()
    }
}

pub struct Iter<'a> {
    mem: &'a Memory<'a>,
    index: usize,
}

use std::{
    hash::{DefaultHasher, Hash},
    slice,
};

impl<'a> IntoIterator for &'a Memory<'a> {
    type Item = u64;
    type IntoIter = Iter<'a>;

    fn into_iter(self) -> Self::IntoIter {
        Iter { mem: self, index: 1 }
    }
}

impl<'a> Iterator for Iter<'a> {
    type Item = u64;

    fn next(&mut self) -> Option<u64> {
        match self.mem.get(self.index as u16) {
            Err(_) => return None,
            Ok(item) => {
                self.index += 1;

                Some(item)
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ActiveIC {
    Global,
    Local,
}

#[derive(Debug)]
pub enum VMError {
    OutOfBounds {},
    BadDriveOperation,
    InvalidInstruction(u64),
    NotYetImplemented(Instruction),
    /// ×б executed without the ×а that forms its operand
    UnpairedXb,
    DriveErr(mag::DriveError),
}

use crate::vm::instruction::{Instruction::*, *};

impl<'a> VM<'a> {
    pub fn new(
        is: &'a mut Memory<'a>,
        drives: &'a mut [MagDrive; 5],
        tapes: &'a mut [MagTape; 4],
        start: u16,
    ) -> VM<'a> {
        VM {
            memory: is,
            global_ic: start,
            local_ic: 1,
            active_ic: ActiveIC::Global,
            stopped: false,
            mag_system: MagSystem { mag_drives: drives, mag_tapes: tapes },
            mult_low: None,
        }
    }

    pub fn step(&mut self) -> Result<StepResult, VMError> {
        let opcode = self.memory.get(self.next_instr())?;
        let instr = Instruction::from_bytes(opcode)?;
        let mut memory_write: Option<MemoryWrite> = None;
        let mut printer_output: Option<String> = None;
        let mut drum_transfer: Option<DriveOperation> = None;

        match instr {
            Empty => {
                self.increment_ic();
            }
            Ma { a, b, c } => {
                let mb = Instruction::from_bytes(self.memory.get(self.next_instr() + 1)?)?;

                match mb {
                    Mb { b: b2 } => {
                        let op = DriveOperation::from_ma(a, b, c, b2).map_err(VMError::DriveErr)?;
                        self.mag_system
                            .perform_operation(&op, &mut self.memory)
                            .map_err(VMError::DriveErr)?;
                        drum_transfer = Some(op);
                        self.increment_ic();
                    }
                    _ => {
                        return Err(VMError::BadDriveOperation);
                    }
                }
            }
            Mb { b: _ } => {
                self.increment_ic();
            }
            Add { a: l, b: r, c: res, normalize: needs_norm } => {
                let lfloat = Float::from_bytes(self.memory.get(l)?);
                let rfloat = Float::from_bytes(self.memory.get(r)?);
                let mut val = lfloat.add_unnormalized(&rfloat);

                if needs_norm {
                    val.normalize()
                };

                debug!("{lfloat} + {rfloat} = {val}");

                let new_value = val.to_bytes();
                let old_value = self.memory.set(res, new_value)?;
                memory_write = Some(MemoryWrite { address: res, old_value, new_value });
                self.increment_ic();
            }
            Sub { a: l, b: r, c: res, normalize: needs_norm } => {
                let lfloat = Float::from_bytes(self.memory.get(l)?);
                let rfloat = Float::from_bytes(self.memory.get(r)?);
                let mut val = lfloat.sub_unnormalized(&rfloat);

                debug!("{lfloat} - {rfloat} = {val}");
                if needs_norm {
                    val.normalize()
                };

                let new_value = val.to_bytes();
                let old_value = self.memory.set(res, new_value)?;
                memory_write = Some(MemoryWrite { address: res, old_value, new_value });
                self.increment_ic();
            }
            Mult { a: l, b: r, c: res, normalize: needs_norm } => {
                let lfloat = Float::from_bytes(self.memory.get(l)?);
                let rfloat = Float::from_bytes(self.memory.get(r)?);
                let mut val = lfloat.mul_unnormalized(&rfloat);

                if needs_norm {
                    val.normalize()
                };

                let new_value = val.to_bytes();
                let old_value = self.memory.set(res, new_value)?;
                memory_write = Some(MemoryWrite { address: res, old_value, new_value });
                self.increment_ic();
            }
            AddE { a: x, b: y, c: z, normalize: needs_norm } => {
                let lfloat = Float::from_bytes(self.memory.get(x)?);
                let rfloat = Float::from_bytes(self.memory.get(y)?);

                debug!("+E {:032b}", lfloat.mant);
                let mut result = Float::new(lfloat.mant, lfloat.exp + rfloat.exp);
                result.sign = lfloat.sign;

                if needs_norm {
                    result.normalize()
                };

                // alarm if power is > 31

                let new_value = result.to_bytes();
                let old_value = self.memory.set(z, new_value)?;
                memory_write = Some(MemoryWrite { address: z, old_value, new_value });
                self.increment_ic();
            }
            SubE { a: x, b: y, c: z, normalize: needs_norm } => {
                let lfloat = Float::from_bytes(self.memory.get(x)?);
                let rfloat = Float::from_bytes(self.memory.get(y)?);

                let mut result = Float::new(lfloat.mant, lfloat.exp + rfloat.exp);

                if needs_norm {
                    result.normalize()
                };

                // alarm if power is > 31

                let new_value = result.to_bytes();
                let old_value = self.memory.set(z, new_value)?;
                memory_write = Some(MemoryWrite { address: z, old_value, new_value });
                self.increment_ic();
            }
            Ce { a: source, b: new_exp, c: target, normalize } => {
                let mut float = Float::from_bytes(self.memory.get(source)?);

                // The rule is if n >= 0 then new_exp = n, otherwise new_exp = 64 + n
                let exp = new_exp as i8;

                if exp <= 31 {
                    float.exp = exp;
                } else if exp < 64 {
                    float.exp = exp - 64;
                } else {
                    return Err(VMError::OutOfBounds {});
                }

                if normalize {
                    float.normalize();
                }

                let new_value = float.to_bytes();
                let old_value = self.memory.set(target, new_value)?;
                memory_write = Some(MemoryWrite { address: target, old_value, new_value });
                self.increment_ic();
            }
            // E: П(y) = П(z) = 0, M(y) = {x}, M(z) = 2^-32 [x] (Table 1, 013)
            // ×а / ×б: double-length product, always issued as a pair (Table 1, 008/009)
            Xa { a: x, b: y, c: z, normalize: needs_norm } => {
                let lfloat = Float::from_bytes(self.memory.get(x)?);
                let rfloat = Float::from_bytes(self.memory.get(y)?);
                let product = u64::from(lfloat.mant) * u64::from(rfloat.mant);
                let exp = lfloat.exp + rfloat.exp;
                let sign = lfloat.sign ^ rfloat.sign;

                let mut high = Float::new((product >> 32) as u32, exp);
                high.sign = sign;
                let mut low = Float::new(product as u32, exp);
                low.sign = sign;
                self.mult_low = Some(low);

                if needs_norm {
                    high.normalize()
                };

                let new_value = high.to_bytes();
                let old_value = self.memory.set(z, new_value)?;
                memory_write = Some(MemoryWrite { address: z, old_value, new_value });
                self.increment_ic();
            }
            Xb { c: u, normalize: needs_norm } => {
                let mut low = self.mult_low.take().ok_or(VMError::UnpairedXb)?;

                if needs_norm {
                    low.normalize()
                };

                let new_value = low.to_bytes();
                let old_value = self.memory.set(u, new_value)?;
                memory_write = Some(MemoryWrite { address: u, old_value, new_value });
                self.increment_ic();
            }
            I { a, b, c } => {
                let x = Float::from_bytes(self.memory.get(a)?);
                let (int, frac) = x.integer_and_fraction();

                let mut y = Float::new(frac, 0);
                y.sign = x.sign;
                let mut z = Float::new(int, 0);
                z.sign = x.sign;

                self.memory.set(b, y.to_bytes())?;
                let new_value = z.to_bytes();
                let old_value = self.memory.set(c, new_value)?;
                memory_write = Some(MemoryWrite { address: c, old_value, new_value });
                self.increment_ic();
            }
            // TODO: Fix offset since right shift is _negative_
            ShiftAll { a, b, c } => {
                let val = self.memory.get(a)?;
                let shifted = if b <= 31 { val << b } else { val >> (b - 64) };

                let new_value = shifted;
                let old_value = self.memory.set(c, new_value)?;
                memory_write = Some(MemoryWrite { address: c, old_value, new_value });
                self.increment_ic();
            }
            Shift { a, b, c } => {
                let mut float = Float::from_bytes(self.memory.get(a)?);

                if b < 64 {
                    // this should check <= 31 but first need to fix helpers in compile-pp
                    float.mant <<= b
                } else {
                    float.mant >>= b - 64
                };

                float.exp = 0;
                let new_value = float.to_bytes();
                let old_value = self.memory.set(c, new_value)?;
                memory_write = Some(MemoryWrite { address: c, old_value, new_value });
                self.increment_ic();
            }
            TN { a: source, c: target, normalize: needs_norm } => {
                let mut val = Float::from_bytes(self.memory.get(source)?);

                if needs_norm {
                    val.normalize()
                };

                let new_value = val.to_bytes();
                let old_value = self.memory.set(target, new_value)?;
                memory_write = Some(MemoryWrite { address: target, old_value, new_value });
                self.increment_ic();
            }
            TExp { a: source, c: target, normalize: needs_norm } => {
                let val = Float::from_bytes(self.memory.get(source)?);

                warn!("Transferring exponent {} from {}", val.exp, val);

                let mut res = if needs_norm {
                    Float::from_int(val.exp.into())
                } else {
                    Float::from_bytes(val.exp as u64)
                };

                let new_value = res.to_bytes();
                let old_value = self.memory.set(target, new_value)?;
                memory_write = Some(MemoryWrite { address: target, old_value, new_value });
                self.increment_ic();
            }
            TSign { a: source, b: sign, c: target, normalize: needs_norm } => {
                let mut val = Float::from_bytes(self.memory.get(source)?);
                let sign = Float::from_bytes(self.memory.get(sign)?);

                val.sign ^= sign.sign;

                if needs_norm {
                    val.normalize()
                };

                let new_value = val.to_bytes();
                let old_value = self.memory.set(target, new_value)?;
                memory_write = Some(MemoryWrite { address: target, old_value, new_value });
                self.increment_ic();
            }
            TMod { a: source, c: target, normalize: needs_norm } => {
                let mut val = Float::from_bytes(self.memory.get(source)?);

                if needs_norm {
                    val.normalize()
                };

                val.sign = false;
                let new_value = val.to_bytes();
                let old_value = self.memory.set(target, new_value)?;
                memory_write = Some(MemoryWrite { address: target, old_value, new_value });
                self.increment_ic();
            }
            TMin { a: source, c: target, normalize: needs_norm } => {
                let mut val = Float::from_bytes(self.memory.get(source)?);

                // z = -x (Table 1, 003): only the sign of the number changes
                val.sign = !val.sign;
                if needs_norm {
                    val.normalize();
                }
                let new_value = val.to_bytes();

                debug!(
                    "{}: tmin {source} {target} {needs_norm} {}",
                    self.global_ic, new_value as i64
                );
                let old_value = self.memory.set(target, new_value)?;
                memory_write = Some(MemoryWrite { address: target, old_value, new_value });
                self.increment_ic();
            }
            CCCC { b: cell, c: addr } => {
                if cell != 0 {
                    // Stores the central counter in the third address of cell a (Table 1, 01C)
                    let old_value = self.memory.get(cell)?;
                    let mut new_value = old_value;
                    new_value.set_bits(0..11, self.global_ic as u64);
                    let old_value = self.memory.set(cell, new_value)?;
                    memory_write = Some(MemoryWrite { address: cell, old_value, new_value });
                }
                self.global_ic = addr as u16;
                self.active_ic = ActiveIC::Global;
            }
            CLCC { c: addr } => {
                self.local_ic = addr as u16;
                self.active_ic = ActiveIC::Local;
            }
            JCC => {
                self.active_ic = ActiveIC::Global;
                self.increment_ic();
            }
            AICarry { a: p, b: q, c: r } => {
                let left = self.memory.get(p)?;
                let right = self.memory.get(q)?;

                let (mut result, _) = left.overflowing_add(right);
                let wrapping_carry = result.get_bits(39..40);

                result.set_bits(39..63, 0);
                // The carry out of the 39th place is added into the 1st (Table 1, 112)
                result += wrapping_carry;

                let new_value = result;
                let old_value = self.memory.set(r, new_value)?;
                memory_write = Some(MemoryWrite { address: r, old_value, new_value });
                self.increment_ic();
            }
            AI { a: p, b: q, c: r } => {
                let left = self.memory.get(p)?;
                let right = self.memory.get(q)?;

                let mut result = left.get_bits(0..33) + right.get_bits(0..33);
                result.set_bits(33..39, self.memory.get(p)?.get_bits(33..39));
                // info!("A1 : {} {} {}", p, q, r);

                // info!("AI {:039b}", left);
                // info!("AI {:039b}", right);
                // info!("AI {:039b}", result);

                let new_value = result;
                let old_value = self.memory.set(r, new_value)?;
                memory_write = Some(MemoryWrite { address: r, old_value, new_value });
                self.increment_ic();
            }
            LogMult { a, b, c } => {
                let left = self.memory.get(a)?;
                let right = self.memory.get(b)?;
                let result = left & right;

                let new_value = result;
                let old_value = self.memory.set(c, new_value)?;
                memory_write = Some(MemoryWrite { address: c, old_value, new_value });
                self.increment_ic();
            }
            Comp { a, b, c } => {
                use std::cmp::*;

                let left = Float::from_bytes(self.memory.get(a)?);
                let right = Float::from_bytes(self.memory.get(b)?);

                let branch = match left.exp.cmp(&right.exp) {
                    Ordering::Greater => left.sign,
                    Ordering::Less => !right.sign,
                    Ordering::Equal => {
                        match (left.sign, right.sign) {
                            // want to check left mant < right mant
                            (true, true) => left.mant < right.mant,
                            (true, false) => false,
                            (false, true) => true,
                            (false, false) => right.mant > left.mant,
                        }
                    }
                };

                if left.to_float() < 0.0001 {
                    debug!("CMP' {} < {} = {}", left.mant, right.mant, branch);
                } else {
                    debug!("CMP {:10.5} < {:10.5} = {}", left, right, branch);
                }
                if branch {
                    debug!("Branching: {} -> {}", self.next_instr(), c);
                    self.set_ic(c);
                } else {
                    self.increment_ic();
                }
            }

            CompMod { a, b, c } => {
                use std::cmp::*;

                let left = Float::from_bytes(self.memory.get(a)?);
                let right = Float::from_bytes(self.memory.get(b)?);

                let branch = match left.exp.cmp(&right.exp) {
                    Ordering::Less => right.mant != 0,
                    Ordering::Equal => left.mant < right.mant,
                    _ => false,
                };

                if branch {
                    debug!("Branching: {} -> {}", self.next_instr(), c);
                    self.set_ic(c);
                } else {
                    self.increment_ic();
                }
            }
            CompWord { a, b, c } => {
                let left = self.memory.get(a)?.get_bits(0..39);
                let right = self.memory.get(b)?.get_bits(0..39);

                debug!(
                    "CMPWD {:?} {:?}",
                    Instruction::from_bytes(left),
                    Instruction::from_bytes(right)
                );
                if left != right {
                    debug!("{left} != {right}");
                    debug!("Branching {} -> {}", self.next_instr(), c);
                    self.set_ic(c);
                } else {
                    self.increment_ic();
                }
            }
            PN { a } => {
                let value = self.memory.get(a)?;
                let hex_output = format!("{:010x}", value.get_bits(0..39));
                printer_output = Some(hex_output);
                self.increment_ic();
            }
            Stop => {
                self.stopped = true;
            }
            Stop28 => {
                self.stopped = true;
            }
            i => {
                self.stopped = true;
                return Err(VMError::NotYetImplemented(i));
            }
        }

        Ok(StepResult { instruction: instr, write: memory_write, printer_output, drum_transfer })
    }

    pub fn snapshot(&self) -> VMState {
        VMState {
            is: *self.memory.is,
            drives: *self.mag_system.mag_drives,
            tapes: self.mag_system.mag_tapes.clone(),
            local_ic: self.local_ic,
            global_ic: self.global_ic,
            active_ic: self.active_ic,
            stopped: self.stopped,
        }
    }

    pub fn restore(&mut self, state: &VMState) {
        *self.memory.is = state.is;
        *self.mag_system.mag_drives = state.drives;
        self.mag_system.mag_tapes.clone_from(&state.tapes);
        self.local_ic = state.local_ic;
        self.global_ic = state.global_ic;
        self.active_ic = state.active_ic;
        self.stopped = state.stopped;
    }

    /// Both instruction counters and which one is active.
    pub fn control_state(&self) -> (u16, u16, bool) {
        (self.global_ic, self.local_ic, matches!(self.active_ic, ActiveIC::Local))
    }

    pub fn next_instr(&self) -> u16 {
        match &self.active_ic {
            ActiveIC::Global => self.global_ic,
            ActiveIC::Local => self.local_ic,
        }
    }

    fn increment_ic(&mut self) -> () {
        match &self.active_ic {
            ActiveIC::Global => self.global_ic += 1,
            ActiveIC::Local => self.local_ic += 1,
        }
    }

    fn set_ic(&mut self, ix: u16) -> () {
        match &self.active_ic {
            ActiveIC::Global => self.global_ic = ix as u16,
            ActiveIC::Local => self.local_ic = ix as u16,
        }
    }
}
