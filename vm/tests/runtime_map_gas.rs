use std::{
    hash::Hasher,
    sync::atomic::{AtomicUsize, Ordering},
};

use silex_builder::EnvironmentBuilder;
use silex_compiler::Compiler;
use silex_lexer::Lexer;
use silex_parser::Parser;
use xelis_vm::{
    tid,
    traits::{DynEq, DynHash},
    EnvironmentError,
    FunctionHandler,
    ModuleMetadata,
    Opaque,
    OwnedValue,
    SysCallResult,
    Type,
    VMError,
    VM,
};

static HASH_CALLS: AtomicUsize = AtomicUsize::new(0);
static EQ_CALLS: AtomicUsize = AtomicUsize::new(0);
static HASH_COSTS: AtomicUsize = AtomicUsize::new(0);
static EQ_COSTS: AtomicUsize = AtomicUsize::new(0);

struct Rates {
    hash: u64,
    eq: u64,
}

tid! { impl<'a> TidAble<'a> for Rates }

#[derive(Debug, Clone, Opaque)]
#[opaque(
    hash_cost = {
        HASH_COSTS.fetch_add(1, Ordering::Relaxed);
        context.get::<Rates>().unwrap().hash
    },
    eq_cost = {
        EQ_COSTS.fetch_add(1, Ordering::Relaxed);
        context.get::<Rates>().unwrap().eq
    }
)]
struct Probe {
    id: u64,
}

impl DynHash for Probe {
    fn dyn_hash(&self, state: &mut dyn Hasher) {
        HASH_CALLS.fetch_add(1, Ordering::Relaxed);
        // Deliberately collide to exercise every candidate comparison.
        state.write_u8(0);
    }
}

impl DynEq for Probe {
    fn is_equal(&self, other: &dyn DynEq) -> bool {
        EQ_CALLS.fetch_add(1, Ordering::Relaxed);
        other
            .as_any()
            .downcast_ref::<Self>()
            .is_some_and(|other| self.id == other.id)
    }
}

fn execute(
    code: &str,
    hash_cost: u64,
    eq_cost: u64,
    limit: u64,
) -> (Result<OwnedValue, VMError>, u64) {
    for counter in [&HASH_CALLS, &EQ_CALLS, &HASH_COSTS, &EQ_COSTS] {
        counter.store(0, Ordering::Relaxed);
    }
    let mut builder = EnvironmentBuilder::<()>::default();
    let ty = Type::Opaque(builder.register_opaque::<Probe>("Probe", true));
    builder.register_native_function(
        "probe",
        None,
        vec![("id", Type::U64)],
        unsafe {
            FunctionHandler::sync_unchecked(|_, params, _, _, heap| {
                Ok(SysCallResult::Return(
                    Probe {
                        id: params[0].as_u64(heap)?,
                    }
                    .into(),
                ))
            })
        },
        0,
        Some(ty),
    );
    let tokens = Lexer::new(code).collect::<Result<Vec<_>, _>>().unwrap();
    let (program, _) = Parser::with(tokens.into_iter(), &builder).parse().unwrap();
    let environment = builder.build();
    let module = Compiler::new(&program, &environment).compile().unwrap();
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    })
    .unwrap();
    vm.invoke_entry_chunk(0).unwrap();
    vm.context_mut().set_gas_limit(limit);
    vm.context_mut().insert(Rates { hash: hash_cost, eq: eq_cost });
    let result = vm.run_blocking();
    (result, vm.context().current_gas_usage())
}

// One test keeps the operation counters isolated across VM executions.
#[test]
fn programs_pay_for_matches_and_result_export() {
    let returning_map = "entry main() -> map<Probe, u64> { let m: map<Probe, u64> = { probe(1u64): 1u64 }; return m }";
    for (code, hashes, comparisons, matches) in [
        (returning_map, 2, 0, 0),
        ("entry main() { let m: map<Probe, u64> = {}; m.insert(probe(1u64), 1u64); m.insert(probe(2u64), 2u64); m.insert(probe(3u64), 3u64); assert(!m.contains_key(probe(4u64))); return 0 }", 4, 6, 0),
        ("entry main() -> map<Probe, u64> { let m: map<Probe, u64> = { probe(1u64): 1u64, probe(2u64): 2u64, probe(3u64): 3u64 }; return m }", 6, 6, 0),
        ("entry main() -> map<u64, map<Probe, u64>> { let m: map<Probe, u64> = { probe(1u64): 1u64 }; let outer: map<u64, map<Probe, u64>> = { 0u64: m }; return outer }", 2, 0, 0),
        ("entry main() { let m: map<Probe, u64> = { probe(1u64): 1u64 }; assert(m.contains_key(probe(1u64))); return 0 }", 2, 1, 1),
    ] {
        let (result, baseline) = execute(code, 0, 0, u64::MAX);
        result.unwrap();
        let (result, charged) = execute(code, 7, 11, u64::MAX);
        result.unwrap();
        assert_eq!(charged - baseline, hashes as u64 * 7 + (hashes + matches) as u64 * 11, "{code}");
        assert_eq!(HASH_CALLS.load(Ordering::Relaxed), hashes);
        assert_eq!(HASH_COSTS.load(Ordering::Relaxed), hashes);
        assert_eq!(EQ_CALLS.load(Ordering::Relaxed), comparisons);
        assert_eq!(EQ_COSTS.load(Ordering::Relaxed), hashes + matches);
    }

    let (_, baseline) = execute(returning_map, 0, 0, u64::MAX);
    // The constructor fits. The second hash, during final export, must fail
    // before invoking the dynamic implementation rather than run unpaid.
    let (result, used) = execute(returning_map, 7, 11, baseline + 7 + 11);
    assert!(matches!(
        result,
        Err(VMError::EnvironmentError(
            EnvironmentError::NotEnoughGas { .. }
        ))
    ));
    assert_eq!(used, baseline + 7 + 11);
    assert_eq!(HASH_CALLS.load(Ordering::Relaxed), 1);
}

#[test]
fn built_in_map_gas_is_stable_across_fresh_executions() {
    let source = "
        entry main() {
            let m: map<u256, u64> = {};
            let i = 0u64;
            while i < 100u64 {
                m.insert(i as u256, i);
                i += 1u64;
            }
            assert(m.contains_key(0u256));
            return i
        }
    ";
    let builder = EnvironmentBuilder::<()>::default();
    let tokens = Lexer::new(source).collect::<Result<Vec<_>, _>>().unwrap();
    let (program, _) = Parser::with(tokens.into_iter(), &builder).parse().unwrap();
    let environment = builder.build();
    let module = Compiler::new(&program, &environment).compile().unwrap();

    const EXPECTED_GAS: u64 = 20_232;
    for limit in [EXPECTED_GAS, EXPECTED_GAS - 1].into_iter().cycle().take(32) {
        let mut vm = VM::default();
        vm.append_module(ModuleMetadata {
            module: (&module).into(),
            environment: (&environment).into(),
            metadata: (&()).into(),
        })
        .unwrap();
        vm.invoke_entry_chunk(0).unwrap();
        vm.context_mut().set_gas_limit(limit);
        let result = vm.run_blocking();
        if limit == EXPECTED_GAS {
            assert_eq!(result.unwrap(), OwnedValue::from(100u64));
            assert_eq!(vm.context().current_gas_usage(), EXPECTED_GAS);
        } else {
            assert!(matches!(
                result,
                Err(VMError::EnvironmentError(EnvironmentError::NotEnoughGas {
                    limit,
                    actual: EXPECTED_GAS,
                })) if limit == EXPECTED_GAS - 1
            ));
        }
    }
}
