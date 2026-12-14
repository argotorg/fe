use crate::solver::Query;
use rustc_hash::FxHashMap;
use sonatina_ir::{
    BlockId, Function, InstId, Module, Type, U256, Value, ValueId,
    inst::{
        BinaryInstKind as Binary, CastInstKind as Cast, InstClassKind, UnaryInstKind as Unary,
        control_flow::{Br, BrTable, Call, Jump, Phi, Return, Unreachable},
        data::{
            AggMake, EnumAssertVariant, EnumExtract, EnumIsVariant, EnumMake, EnumTag, ExtractValue,
        },
        downcast,
        evm::{EvmInvalid, EvmRevert, EvmStop},
    },
    module::FuncRef,
    types::EnumVariantRef,
};

pub enum Outcome {
    Pass,
    Counterexample {
        terminal: String,
        inputs: Vec<(String, String)>,
    },
    Inconclusive(String),
}

#[derive(Clone)]
enum Term {
    Word(String),
    Aggregate(Vec<Term>),
    Variant(EnumVariantRef, Vec<Term>),
}

impl Term {
    fn word(&self) -> Result<&str, String> {
        match self {
            Self::Word(word) => Ok(word),
            _ => Err("expected a scalar".into()),
        }
    }
}

fn width(ty: Type) -> Result<u16, String> {
    match ty {
        Type::I1 => Ok(1),
        Type::I8 => Ok(8),
        Type::I16 => Ok(16),
        Type::I32 => Ok(32),
        Type::I64 => Ok(64),
        Type::I128 => Ok(128),
        Type::I256 => Ok(256),
        // Enum tags compare only within the same enum and hold its variant index.
        Type::EnumTag(_) => Ok(256),
        _ => Err(format!("unsupported scalar type {ty:?}")),
    }
}

fn literal(n: U256, bits: u16) -> String {
    format!("(_ bv{n} {bits})")
}

#[derive(Clone)]
struct Frame {
    function: FuncRef,
    block: BlockId,
    instructions: Vec<InstId>,
    pc: usize,
    bindings: FxHashMap<ValueId, Term>,
    returns: Vec<ValueId>,
    visits: FxHashMap<BlockId, u32>,
}

impl Frame {
    fn new(
        module: &Module,
        function: FuncRef,
        arguments: Vec<Term>,
        returns: Vec<ValueId>,
    ) -> Result<Self, String> {
        module
            .func_store
            .try_view(function, |f| {
                let block = f.layout.entry_block().ok_or("missing function body")?;
                if f.arg_values.len() != arguments.len() {
                    return Err("call argument count mismatch".into());
                }
                Ok(Self {
                    function,
                    block,
                    pc: 0,
                    instructions: f.layout.iter_inst(block).collect(),
                    returns,
                    bindings: f.arg_values.iter().copied().zip(arguments).collect(),
                    visits: [(block, 1)].into_iter().collect(),
                })
            })
            .ok_or("missing function")?
    }

    fn read(&self, f: &Function, id: ValueId) -> Result<Term, String> {
        if let Some(value) = self.bindings.get(&id) {
            return Ok(value.clone());
        }
        let bits = width(f.dfg.value_ty(id))?;
        let n = match f.dfg.value(id) {
            Value::Immediate { imm, .. } => imm.as_i256().to_u256(),
            Value::Zero { .. } => U256::zero(),
            _ => return Err(format!("unbound value {id:?}")),
        };
        Ok(Term::Word(literal(n, bits)))
    }

    fn jump(&mut self, f: &Function, dest: BlockId) -> Result<(), String> {
        let visits = self.visits.entry(dest).or_default();
        *visits += 1;
        if *visits > 32 {
            return Err("block visit limit reached (32)".into());
        }
        let instructions: Vec<_> = f.layout.iter_inst(dest).collect();
        // Phi nodes on the same incoming edge read the old bindings simultaneously.
        let mut incoming = Vec::new();
        for &inst in &instructions {
            let Some(phi) = downcast::<&Phi>(f.inst_set(), f.dfg.inst(inst)) else {
                break;
            };
            let (value, _) = phi
                .args()
                .iter()
                .find(|(_, b)| *b == self.block)
                .ok_or("missing phi predecessor")?;
            incoming.push((f.dfg.inst_results(inst)[0], self.read(f, *value)?));
        }
        self.pc = incoming.len();
        self.bindings.extend(incoming);
        self.block = dest;
        self.instructions = instructions;
        Ok(())
    }
}

#[derive(Clone)]
struct Path {
    query: Query,
    frames: Vec<Frame>,
    steps: usize,
}

enum Step {
    Continue,
    Fork(Vec<Path>),
    Pruned,
    Success,
    Failure(String),
}

pub fn check(module: &Module, entry: FuncRef) -> Outcome {
    execute(module, entry).unwrap_or_else(Outcome::Inconclusive)
}

fn execute(module: &Module, entry: FuncRef) -> Result<Outcome, String> {
    let mut work = vec![Path {
        query: Query::default(),
        frames: vec![Frame::new(module, entry, vec![], vec![])?],
        steps: 0,
    }];
    let mut paths = 0;
    let mut finished = false;
    while let Some(mut path) = work.pop() {
        paths += 1;
        if paths > 256 {
            return Err("path limit reached (256)".into());
        }
        loop {
            path.steps += 1;
            if path.steps > 10_000 {
                return Err("instruction limit reached (10000)".into());
            }
            let func = path.frames.last().unwrap().function;
            let step = module
                .func_store
                .view(func, |f| step(module, f, &mut path))?;
            match step {
                Step::Continue => (),
                Step::Fork(other) => work.extend(other),
                Step::Pruned => break,
                Step::Success => {
                    finished |= path.query.feasible()?;
                    break;
                }
                Step::Failure(terminal) => {
                    return Ok(Outcome::Counterexample {
                        terminal,
                        inputs: path.query.witness()?,
                    });
                }
            }
        }
    }
    if !finished {
        return Err("assumptions excluded every execution".into());
    }
    Ok(Outcome::Pass)
}

fn step(module: &Module, f: &Function, path: &mut Path) -> Result<Step, String> {
    let frame = path.frames.last_mut().unwrap();
    let id = *frame
        .instructions
        .get(frame.pc)
        .ok_or("block ended without terminator")?;
    let inst = f.dfg.inst(id);
    let results = f.dfg.inst_results(id);
    frame.pc += 1;
    if let Some(jump) = downcast::<&Jump>(f.inst_set(), inst) {
        frame.jump(f, *jump.dest())?;
        return Ok(Step::Continue);
    }
    if let Some(br) = downcast::<&Br>(f.inst_set(), inst) {
        let cond = frame.read(f, *br.cond())?;
        let mut other = path.clone();
        path.query.assume(&format!("(= {} #b1)", cond.word()?));
        other.query.assume(&format!("(= {} #b0)", cond.word()?));
        let yes = path.query.feasible()?;
        let no = other.query.feasible()?;
        if no {
            other.frames.last_mut().unwrap().jump(f, *br.z_dest())?;
        }
        if yes {
            path.frames.last_mut().unwrap().jump(f, *br.nz_dest())?;
            return Ok(if no {
                Step::Fork(vec![other])
            } else {
                Step::Continue
            });
        }
        if no {
            *path = other;
            return Ok(Step::Continue);
        }
        return Ok(Step::Pruned);
    }
    if let Some(table) = downcast::<&BrTable>(f.inst_set(), inst) {
        let value = frame.read(f, *table.scrutinee())?;
        let mut candidates = Vec::new();
        let mut fallback = path.clone();
        for (case, dest) in table.table() {
            let case = path.frames.last().unwrap().read(f, *case)?;
            let cond = format!("(= {} {})", value.word()?, case.word()?);
            let mut branch = fallback.clone();
            branch.query.assume(&cond);
            if branch.query.feasible()? {
                branch.frames.last_mut().unwrap().jump(f, *dest)?;
                candidates.push(branch);
            }
            fallback.query.assume(&format!("(not {cond})"));
        }
        if fallback.query.feasible()? {
            let dest = table
                .default()
                .ok_or("reachable case without a switch target")?;
            fallback.frames.last_mut().unwrap().jump(f, dest)?;
            candidates.push(fallback);
        }
        return Ok(if let Some(next) = candidates.pop() {
            *path = next;
            Step::Fork(candidates)
        } else {
            Step::Pruned
        });
    }
    if let Some(call) = downcast::<&Call>(f.inst_set(), inst) {
        let args = call
            .args()
            .iter()
            .map(|v| frame.read(f, *v))
            .collect::<Result<Vec<_>, _>>()?;
        let callee = *call.callee();
        let sig = module.ctx.get_sig(callee).ok_or("missing call signature")?;
        if sig.linkage() == sonatina_ir::Linkage::External {
            match (sig.name(), args.as_slice(), results) {
                ("__fe_spec_word", [mask], [result]) => {
                    let input = path.query.input(256);
                    path.query
                        .assume(&format!("(= (bvand {input} {}) {input})", mask.word()?));
                    frame.bindings.insert(*result, Term::Word(input));
                }
                ("__fe_spec_assume", [cond], []) => {
                    path.query.assume(&format!("(= {} #b1)", cond.word()?));
                    if !path.query.feasible()? {
                        return Ok(Step::Pruned);
                    }
                }
                _ => return Err(format!("unsupported external call {}", sig.name())),
            }
        } else {
            if path.frames.len() >= 32 {
                return Err("call depth limit reached (32)".into());
            }
            path.frames
                .push(Frame::new(module, callee, args, results.to_vec())?);
        }
        return Ok(Step::Continue);
    }
    if let Some(ret) = downcast::<&Return>(f.inst_set(), inst) {
        let values = ret
            .args()
            .iter()
            .map(|v| frame.read(f, *v))
            .collect::<Result<Vec<_>, _>>()?;
        let popped = path.frames.pop().unwrap();
        if let Some(caller) = path.frames.last_mut() {
            if popped.returns.len() != values.len() {
                return Err("return arity mismatch".into());
            }
            caller
                .bindings
                .extend(popped.returns.into_iter().zip(values));
            return Ok(Step::Continue);
        }
        return Ok(Step::Success);
    }
    if downcast::<&EvmStop>(f.inst_set(), inst).is_some() {
        if path.frames.len() != 1 {
            return Err("explicit EVM stop before test completion".into());
        }
        return Ok(Step::Success);
    }
    if downcast::<&EvmRevert>(f.inst_set(), inst).is_some()
        || downcast::<&EvmInvalid>(f.inst_set(), inst).is_some()
        || downcast::<&Unreachable>(f.inst_set(), inst).is_some()
    {
        return Ok(Step::Failure(inst.as_text().into()));
    }

    let get = |v: &ValueId| frame.read(f, *v);
    let field = |v: &ValueId| match f.dfg.value(*v) {
        Value::Immediate { imm, .. } => usize::try_from(imm.as_i256().to_u256())
            .map_err(|_| "field index out of range".to_string()),
        _ => Err("symbolic aggregate field index".into()),
    };
    // Checked arithmetic returns the low word and an overflow bit. Extending
    // by a full operand width keeps even the largest product exact.
    if let InstClassKind::Binary(
        kind @ (Binary::Uaddo
        | Binary::Saddo
        | Binary::Usubo
        | Binary::Ssubo
        | Binary::Umulo
        | Binary::Smulo),
    ) = inst.kind()
    {
        let operands = inst.collect_values();
        let [lhs, rhs] = operands.as_slice() else {
            return Err("checked arithmetic arity".into());
        };
        let [result, overflow] = results else {
            return Err("checked arithmetic result arity".into());
        };
        let bits = width(f.dfg.value_ty(*result))?;
        let op = match kind {
            Binary::Uaddo | Binary::Saddo => "bvadd",
            Binary::Usubo | Binary::Ssubo => "bvsub",
            _ => "bvmul",
        };
        let extend = if matches!(kind, Binary::Saddo | Binary::Ssubo | Binary::Smulo) {
            "sign_extend"
        } else {
            "zero_extend"
        };
        let a = get(lhs)?;
        let b = get(rhs)?;
        let wide = path.query.define(
            2 * bits,
            format!(
                "({op} ((_ {extend} {bits}) {}) ((_ {extend} {bits}) {}))",
                a.word()?,
                b.word()?
            ),
        );
        let low = path
            .query
            .define(bits, format!("((_ extract {} 0) {wide})", bits - 1));
        let flag = path.query.define(
            1,
            format!("(ite (= {wide} ((_ {extend} {bits}) {low})) #b0 #b1)"),
        );
        frame.bindings.insert(*result, Term::Word(low));
        frame.bindings.insert(*overflow, Term::Word(flag));
        return Ok(Step::Continue);
    }
    let add_value = if let Some(op) = downcast::<&AggMake>(f.inst_set(), inst) {
        Term::Aggregate(op.values().iter().map(get).collect::<Result<_, _>>()?)
    } else if let Some(op) = downcast::<&ExtractValue>(f.inst_set(), inst) {
        let Term::Aggregate(fields) = get(op.dest())? else {
            return Err("expected aggregate".into());
        };
        fields.get(field(op.idx())?).ok_or("invalid field")?.clone()
    } else if let Some(op) = downcast::<&EnumMake>(f.inst_set(), inst) {
        Term::Variant(
            *op.variant(),
            op.values().iter().map(get).collect::<Result<_, _>>()?,
        )
    } else if let Some(op) = downcast::<&EnumTag>(f.inst_set(), inst) {
        let Term::Variant(variant, _) = get(op.value())? else {
            return Err("expected enum".into());
        };
        Term::Word(literal(
            variant.index().into(),
            width(f.dfg.value_ty(results[0]))?,
        ))
    } else if let Some(op) = downcast::<&EnumIsVariant>(f.inst_set(), inst) {
        let Term::Variant(variant, _) = get(op.value())? else {
            return Err("expected enum".into());
        };
        Term::Word(
            if variant == *op.variant() {
                "#b1"
            } else {
                "#b0"
            }
            .into(),
        )
    } else if let Some(op) = downcast::<&EnumAssertVariant>(f.inst_set(), inst) {
        let Term::Variant(variant, _) = get(op.value())? else {
            return Err("expected enum".into());
        };
        return Ok(if variant == *op.variant() {
            Step::Continue
        } else {
            Step::Failure(inst.as_text().into())
        });
    } else if let Some(op) = downcast::<&EnumExtract>(f.inst_set(), inst) {
        let Term::Variant(variant, fields) = get(op.value())? else {
            return Err("expected enum".into());
        };
        if variant != *op.variant() {
            return Err("invalid enum projection".into());
        }
        fields
            .get(field(op.field())?)
            .ok_or("invalid enum field")?
            .clone()
    } else {
        let operands = inst.collect_values();
        let args = operands.iter().map(get).collect::<Result<Vec<_>, _>>()?;
        let bits = results
            .first()
            .map(|v| width(f.dfg.value_ty(*v)))
            .transpose()?
            .ok_or_else(|| format!("unsupported {}", inst.as_text()))?;
        let expr = scalar_expression(f, inst, &operands, &args, bits)?;
        Term::Word(path.query.define(bits, expr))
    };
    let [result] = results else {
        return Err(format!("unsupported result arity for {}", inst.as_text()));
    };
    frame.bindings.insert(*result, add_value);
    Ok(Step::Continue)
}

fn scalar_expression(
    f: &Function,
    inst: &dyn sonatina_ir::Inst,
    operands: &[ValueId],
    args: &[Term],
    bits: u16,
) -> Result<String, String> {
    let bv = |i: usize| args[i].word();
    let unsupported = || format!("unsupported {}", inst.as_text());
    let expr = match (inst.kind(), operands) {
        (InstClassKind::Unary(kind), [_]) => {
            let a = bv(0)?;
            match kind {
                Unary::Not => format!("(bvnot {a})"),
                Unary::Neg => format!("(bvneg {a})"),
                Unary::IsZero => format!(
                    "(ite (= {a} {}) #b1 #b0)",
                    literal(0.into(), width(f.dfg.value_ty(operands[0]))?)
                ),
                _ => return Err(unsupported()),
            }
        }
        (InstClassKind::Cast(kind), [source]) => {
            let a = bv(0)?;
            let from = width(f.dfg.value_ty(*source))?;
            match kind {
                Cast::Zext | Cast::Sext if bits >= from => {
                    let op = if kind == Cast::Zext {
                        "zero_extend"
                    } else {
                        "sign_extend"
                    };
                    format!("((_ {op} {}) {a})", bits - from)
                }
                Cast::Trunc if bits <= from => format!("((_ extract {} 0) {a})", bits - 1),
                Cast::Bitcast if bits == from => a.into(),
                _ => return Err(unsupported()),
            }
        }
        (InstClassKind::Binary(kind), [_, _]) => {
            let (a, b) = (bv(0)?, bv(1)?);
            let (op, comparison) = match kind {
                Binary::Add => ("bvadd", false),
                Binary::Sub => ("bvsub", false),
                Binary::Mul => ("bvmul", false),
                Binary::And => ("bvand", false),
                Binary::Or => ("bvor", false),
                Binary::Xor => ("bvxor", false),
                Binary::Eq => ("=", true),
                Binary::Ne => ("distinct", true),
                Binary::Lt => ("bvult", true),
                Binary::Le => ("bvule", true),
                Binary::Gt => ("bvugt", true),
                Binary::Ge => ("bvuge", true),
                Binary::Slt => ("bvslt", true),
                Binary::Sle => ("bvsle", true),
                Binary::Sgt => ("bvsgt", true),
                Binary::Sge => ("bvsge", true),
                // Sonatina writes the shift amount first. SMT-LIB writes it second.
                Binary::Shl => return Ok(format!("(bvshl {b} {a})")),
                Binary::Shr => return Ok(format!("(bvlshr {b} {a})")),
                Binary::Sar => return Ok(format!("(bvashr {b} {a})")),
                _ => return Err(unsupported()),
            };
            let expression = format!("({op} {a} {b})");
            if comparison {
                format!("(ite {expression} #b1 #b0)")
            } else {
                expression
            }
        }
        _ => return Err(unsupported()),
    };
    Ok(expr)
}
