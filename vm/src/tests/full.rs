use std::{
    any::TypeId,
    array::TryFromSliceError,
    hash::Hasher,
    io::Error as IoError,
};

use futures::future::LocalBoxFuture;
use matriochka::{Error, ResultExt};
use silex_builder::EnvironmentBuilder;
use silex_compiler::Compiler;
use silex_environment::{Environment, EnvironmentError};
use silex_lexer::Lexer;
use silex_parser::{Parser, ParserError};
use silex_types::{
    traits::{
        DynEq,
        DynHash,
        DynType,
        JSONHelper,
    },
    Opaque,
    OpaqueValue,
    OwnedValue,
    Primitive,
    PrimitiveInteger,
    RuntimeValue,
    ValueError,
};

use super::*;

#[derive(Debug, Clone, PartialEq, Eq)]
struct NonHashableOpaque;

impl DynType for NonHashableOpaque {
    fn get_type_name(&self) -> &'static str {
        "NonHashableOpaque"
    }

    fn get_type(&self) -> TypeId {
        TypeId::of::<Self>()
    }
}

impl JSONHelper for NonHashableOpaque {}

impl Opaque for NonHashableOpaque {
    fn clone_box(&self) -> Box<dyn Opaque> {
        Box::new(self.clone())
    }
}

impl OpaqueValue for NonHashableOpaque {
    fn as_eq(&self) -> Option<&dyn DynEq> {
        Some(self)
    }

}

#[track_caller]
fn prepare_module(code: &str) -> (Module, Environment<()>) {
    prepare_module_with(code, EnvironmentBuilder::default())
}

#[track_caller]
fn try_prepare_module(code: &str) -> Result<(Module, Environment<()>), Error> {
    try_prepare_module_with(code, EnvironmentBuilder::default())
}

#[track_caller]
fn prepare_module_with<'a>(code: &str, env: EnvironmentBuilder<'a, ()>) -> (Module, Environment<()>) {
    try_prepare_module_with(code, env).expect("prepare module")
}

#[track_caller]
fn try_prepare_module_with<'a>(code: &str, env: EnvironmentBuilder<'a, ()>) -> Result<(Module, Environment<()>), Error> {
    let tokens: Vec<_> = Lexer::new(code).into_iter().collect::<Result<_, _>>()
        .context("tokenizing Silex source")?;
    let (program, _) = Parser::with(tokens.into_iter(), &env).parse()
        // Parser errors borrow the source and cannot be stored in an owned error.
        .map_err(|e| Error::new(IoError::other(e.to_string())))
        .context("parsing Silex source")?;

    let env = env.build();
    let module = Compiler::new(&program, &env).compile()
        .context("compiling Silex program")?;

    Ok((module, env))
}

#[track_caller]
fn try_parse_code_with<'a>(code: &'a str, env: &'a EnvironmentBuilder<'a, ()>) -> Result<(), ParserError<'a>> {
    let tokens: Vec<_> = Lexer::new(code)
        .into_iter()
        .collect::<Result<_, _>>().unwrap();
    
    Parser::with(tokens.into_iter(), &env)
        .parse()
        .map(|_| ())
}

#[track_caller]
fn try_run_code(code: &str, id: u16) -> Result<Primitive, VMError> {
    let (module, environment) = try_prepare_module(code)
        .context("failed to prepare module")?;

    run_internal(module, &environment, id)
}

#[track_caller]
fn run_code_id(code: &str, id: u16) -> Primitive {
    try_run_code(code, id).unwrap()
}

#[track_caller]
fn run_code(code: &str) -> Primitive {
    run_code_id(code, 0)
}

#[track_caller]
fn test_code_expect_return(code: &str, expected: Primitive) {
    assert_eq!(
        run_code(code),
        expected
    );
}

#[track_caller]
fn test_code_id_expect_return(code: &str, expected: Primitive, id: u16) {
    assert_eq!(
        run_code_id(code, id),
        expected
    );
}

#[test]
fn test_byte_decoding_errors_preserve_context_and_cause() {
    for endian in ["le", "be"] {
        let code = format!(
            "entry main() {{ return u64::from_{endian}_bytes(bytes::new()) }}",
        );
        let error = try_run_code(&code, 0).unwrap_err();
        let VMError::EnvironmentError(EnvironmentError::Any(error)) = error else {
            panic!("expected a native decoding error, got {error:?}");
        };
        let diagnostic = format!("{error:#}");
        assert!(diagnostic.contains(&format!("u64::from_{endian}_bytes")));
        assert!(diagnostic.contains("expected 8 bytes, got 0"));
        assert!(error.downcast_ref::<TryFromSliceError>().is_some());
    }
}

#[test]
fn test_max_gas() {
    let code = r#"
        entry main() {
            while true {}

            return 0
        }
    "#;

    let (module, environment) = prepare_module(code);
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.invoke_entry_chunk(0).expect("valid entry chunk");
    vm.context_mut().set_gas_limit(1000);

    assert!(matches!(vm.run_blocking(), Err(VMError::EnvironmentError(EnvironmentError::NotEnoughGas { .. }))));
}

#[test]
fn test_pow() {
    let code = r#"
        entry main() {
            return 2u64 ** 10
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1024)));
}

#[test]
fn test_pow_assign() {
    let code = r#"
        entry main() {
            let x: u64 = 2;
            x **= 10;
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1024)));
}

#[test]
fn test_u256() {
    let code = r#"
        entry main() {
            let x: u256 = 10;
            let y: u64 = 20;
            return (x + y as u256) as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(30u32.into())));
}

#[test]
fn test_ternary_negative() {
    let code = r#"
        entry main() {
            let x: u64 = 20;
            let y: u64 = x == 10 ? 20 : 30;
            return y
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_isnot_basic() {
    test_code_expect_return("fn main() -> bool { return !false; }", Primitive::Boolean(true));
    test_code_expect_return("fn main() -> bool { return !true; }", Primitive::Boolean(false));
}

#[test]
fn test_isnot_precedence_with_and() {
    test_code_expect_return(
        "fn main() -> bool { let feeless: bool = false; return !feeless && false; }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { let feeless: bool = true; return !feeless && false; }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { let feeless: bool = false; return !feeless && true; }", 
        Primitive::Boolean(true)
    );
}

#[test]
fn test_isnot_precedence_with_and_parentheses() {
    test_code_expect_return(
        "fn main() -> bool { let feeless: bool = false; return (!feeless) && false; }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { let feeless: bool = false; return (!feeless) && true; }", 
        Primitive::Boolean(true)
    );
}

#[test]
fn test_isnot_precedence_with_equals() {
    test_code_expect_return(
        "fn main() -> bool { return !true == false; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !false == true; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !true == true; }", 
        Primitive::Boolean(false)
    );
}

#[test]
fn test_isnot_with_or() {
    test_code_expect_return(
        "fn main() -> bool { return !false || false; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !true || false; }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !true || true; }", 
        Primitive::Boolean(true)
    );
}

#[test]
fn test_isnot_grouped_expression() {
    test_code_expect_return(
        "fn main() -> bool { return !(true && false); }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !(true && true); }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !(false || false); }", 
        Primitive::Boolean(true)
    );
}

#[test]
fn test_isnot_grouped_vs_precedence() {
    test_code_expect_return(
        "fn main() -> bool { return !(true || false); }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !true || false; }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !(false || true); }", 
        Primitive::Boolean(false)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !false || true; }", 
        Primitive::Boolean(true)
    );
}

#[test]
fn test_isnot_chain() {
    test_code_expect_return(
        "fn main() -> bool { let x: bool = true; return !!x; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { let x: bool = false; return !!x; }", 
        Primitive::Boolean(false)
    );
}

#[test]
fn test_isnot_complex_precedence() {
    test_code_expect_return(
        "fn main() -> bool { return !false && true || false; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !true && false || true; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { return !true && true || false; }", 
        Primitive::Boolean(false)
    );
}

#[test]
fn test_isnot_with_variable_expressions() {
    test_code_expect_return(
        "fn main() -> bool { let a: bool = true; let b: bool = false; let c: bool = !a == b; return c; }", 
        Primitive::Boolean(true)
    );
    
    test_code_expect_return(
        "fn main() -> bool { let a: bool = false; let b: bool = false; let c: bool = !a == b; return c; }", 
        Primitive::Boolean(false)
    );
}

#[test]
fn test_isnot_in_conditions() {
    test_code_expect_return(
        "entry main() { let x: bool = false; if !x { return 1; } return 0; }", 
        Primitive::Integer(PrimitiveInteger::U64(1))
    );
    
    test_code_expect_return(
        "entry main() { let x: bool = true; if !x { return 1; } return 0; }", 
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
    
    test_code_expect_return(
        "entry main() { let x: bool = false; if !x && false { return 0; } return 1; }", 
        Primitive::Integer(PrimitiveInteger::U64(1))
    );

    test_code_expect_return(
        "entry main() { let x: bool = false; if !(x && false) { return 0; } return 1; }", 
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
}

#[test]
fn test_isnot_longer_chains() {
    test_code_expect_return("fn main() -> bool { return !!!true; }", Primitive::Boolean(false));
    test_code_expect_return("fn main() -> bool { return !!!!true; }", Primitive::Boolean(true));
    test_code_expect_return("fn main() -> bool { return !!!!!false; }", Primitive::Boolean(true));
    test_code_expect_return("fn main() -> bool { return !!!!!!false; }", Primitive::Boolean(false));
}

#[test]
fn test_isnot_chains_with_variables() {
    test_code_expect_return("fn main() -> bool { let x: bool = false; return !!!x; }", Primitive::Boolean(true));
    test_code_expect_return("fn main() -> bool { let x: bool = true; return !!!!x; }", Primitive::Boolean(true));
}

#[test]
fn test_isnot_chains_with_expressions() {
    test_code_expect_return("fn main() -> bool { return !!(true && false); }", Primitive::Boolean(false));
    test_code_expect_return("fn main() -> bool { return !!!(true || false); }", Primitive::Boolean(false));
    test_code_expect_return("fn main() -> bool { return !!!!(false || false); }", Primitive::Boolean(false));
}

#[test]
fn test_isnot_invalid_sequences() {
    let env = EnvironmentBuilder::<()>::default();
    assert!(try_parse_code_with("fn main() -> bool { return !+true; }", &env).is_err());
    assert!(try_parse_code_with("fn main() -> bool { return !-false; }", &env).is_err());
    assert!(try_parse_code_with("fn main() -> bool { return !*true; }", &env).is_err());
    assert!(try_parse_code_with("fn main() -> bool { return !/false; }", &env).is_err());
    assert!(try_parse_code_with("fn main() -> bool { return !%true; }", &env).is_err());
    assert!(try_parse_code_with("fn main() -> bool { return false !!= false; }", &env).is_err());
}

#[test]
fn test_isnot_valid_edge_cases() {
    test_code_expect_return("fn main() -> bool { return !(true); }", Primitive::Boolean(false));
    test_code_expect_return("fn main() -> bool { let x: bool[] = [!true, !false]; return x[0]; }", Primitive::Boolean(false));
    test_code_expect_return("fn main() -> bool { return !true != false; }", Primitive::Boolean(false));
}

#[test]
fn test_and() {
    let code = r#"
        fn no_call() -> bool {
            return panic("no call")
        }

        entry main() {
            let x: u64 = 10;
            if (x != 10) && no_call() {
                panic("x is not 10")
            }
            return x
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_and_positive() {
    let code = r#"
        fn test() -> bool {
            return true
        }

        entry main() {
            let x: u64 = 10;
            if (x == 10) && test() {
                return x
            }
            return panic("x is not 10")
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_or() {
    let code = r#"
        fn no_call() -> bool {
            return panic("no call")
        }

        entry main() {
            let x: u64 = 10;
            if (x == 10) || no_call() {
                return 0
            }
            return panic("x is not 10")
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_or_negative() {
    let code = r#"
        entry main() {
            let x: u64 = 10;
            if false || (x == 10) {
                return x
            }
            return panic("unexpected")
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_if_else() {
    let code = r#"
        entry main() {
            let x: u64 = 10;
            if x == 20 {
                x = 20
            } else {
                x = 30
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_if_else_positive() {
    let code = r#"
        entry main() {
            let x: u64 = 10;
            if x == 10 {
                x = 20
            } else {
                x = 30
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(20)));
}

#[test]
fn test_if_else_if() {
    let code = r#"
        entry main() {
            let x: u64 = 10;
            if x == 20 {
                x = 20
            } else if x == 10 {
                x = 30
            } else {
                x = 40
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_struct_access() {
    let code = r#"
        struct Test {
            x: u64,
            y: u64
        }

        entry main() {
            let t: Test = Test { x: 10, y: 20 };
            return t.x + t.y
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_struct_assign() {
    let code = r#"
        struct Test {
            x: u64,
            y: u64
        }

        entry main() {
            let t: Test = Test { x: 10, y: 20 };
            t.x = 30;
            return t.x + t.y
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(50)));
}

#[test]
fn test_function_call() {
    let code = r#"
        fn add(a: u64, b: u64) -> u64 {
            return a + b;
        }

        entry main() {
            return add(10, 20);
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_array_in_struct() {
    let code = r#"
        struct Test {
            arr: u64[]
        }

        entry main() {
            let t: Test = Test { arr: [10, 20, 30] };
            return t.arr[0] + t.arr[1] + t.arr[2]
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(60)));
}

#[test]
fn test_nested_loops() {
    let code = r#"
        entry main() {
            let x: u64 = 0;
            for i: u64 = 0; i < 10; i += 1 {
                for j: u64 = 0; j < 10; j += 1 {
                    x = x + 1
                }
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(100)));
}

#[test]
fn test_for_array() {
    let code = r#"
        entry main() {
            let arr: u64[] = [10, 20, 30];
            let x: u64 = 0;
            for i: u32 = 0; i < arr.len(); i += 1 {
                let y: u64 = arr[i];
                x = x + y
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(60)));
}

#[test]
fn test_foreach_range() {
    let code = r#"
        entry main() {
            let x: u64 = 0;
            foreach i in 0..10 {
                x = x + i
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(45)));
}

#[test]
fn test_foreach_range_with_var() {
    let code = r#"
        entry main() {
            let x: u64 = 0;
            let max: u64 = 10;
            foreach i in 0..max {
                x = x + i
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(45)));

    let code = r#"
        entry main() {
            let x: u64 = 0;
            let min: u64 = 0;
            foreach i in min..10 {
                x = x + i
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(45)));

    let code = r#"
        entry main() {
            let x: u64 = 0;
            let min: u64 = 0;
            let max: u64 = 10;
            foreach i in min..max {
                x = x + i
            }
            return x
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(45)));
}

#[test]
fn test_range_contains() {
    let code = r#"
        entry main() {
            let x: bool = (0..10).contains(5);
            return x as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_range() {
    let code = r#"
        entry main() {
            let a: u32 = 5;
            let b: u32 = 15;
            let x: bool = (0u32..10u32).contains(a) && !(0u32..10u32).contains(b);
            let t: range<u32> = a..b;

            return t.max() as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(15)));
}

#[test]
fn test_range_contains_u256() {
    let code = r#"
        entry main() {
            let x: bool = (0u256..10u256).contains(5u256);
            return x as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_range_collect() {
    let code = r#"
        entry main() {
            let x: u64[] = 0..10.collect();
            return x.len() as u64
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_range_type() {
    let code = r#"
        entry main() {
            let x: range<u64> = 0..10;
            return x.count()
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

// #[cfg(not(miri))]
// #[test]
// fn test_stackoverflow() {
//     let code = r#"
//         entry main() {
//             let x: u64 = 0;
//             for i: u64 = 0; i < 1000000; i += 1 {
//                 x = x + 1
//             }
//             return x
//         }"#;

//     assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1000000)));

//     let mut code = r#"
//         entry main() {
//             let a: u64 = 1;
//             let b: u64 = a
//     "#.to_string() + "+ a + a ".repeat(100000).as_str();
//     code.push_str("; return b }");

//     // TODO FIXME
//     todo!("Fix stack overflow test");

//     // assert_eq!(run_code(&code), Primitive::Integer(PrimitiveInteger::U64(10000 * 2 + 1)));
// }

#[test]
fn test_dangling_value_scoped() {
    let code = r#"
        entry main() {
            {
                10 + 5;
            }
            return 0
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
}

#[test]
fn test_dangling_value() {
    let code = r#"
        entry main() {
            10 + 5;
            return 0
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
}

#[test]
fn test_dangling_value_after_jump() {
    let code = r#"
        entry main() {
            if false {}
            10 + 5;
            return 0
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
}

#[test]
fn test_map() {
    let code = r#"
        entry main() {
            let x: map<string, u8> = {};
            x.insert("a", 10u8);
            let a: optional<u8> = x.get("a");
            return a.unwrap() as u64
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_map_inline() {
    let code = r#"
        entry main() {
            return {
                "a": 10u8
            }.get("a").unwrap() as u64
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_map_inline_with_vars() {
    let code = r#"
        entry main() {
            let a: string = "a";
            let b: u8 = 10;
            return {
                a: b
            }.get("a").unwrap() as u64
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_self_reference_2d() {
    let code = r#"
        entry main() {
            let x: u64[][] = [[10]];
            x.push(x[0]);
            x[1][0] = 20;
            return x[0][0]
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_self_reference_struct() {
    let code = r#"
        struct Test {
            x: u64
        }

        entry main() {
            let t: Test[] = [Test { x: 10 }];
            t.push(t[0]);
            t[1].x = 20;
            return t[0].x
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_self_reference_map() {
    let code = r#"
        struct Dummy {
            x: u64
        }
        entry main() {
            let x: map<string, Dummy> = {};
            x.insert("a", Dummy { x: 10 });
            let dummy: Dummy = x.get("a").unwrap();
            x.insert("b", dummy);
            x.get("b").unwrap().x = 20;

            assert(!is_same_ptr(x.get("a").unwrap(), x.get("b").unwrap()));

            return x.get("a").unwrap().x
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_enum() {
    let code = r#"
        enum Test {
            A,
            B { value: u64 }
        }

        entry main() {
            let x: Test = Test::B { value: 10 };
            return 10
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_array_slice() {
    // Slice copy the array
    let code = r#"
        entry main() {
            let x: u64[] = [10, 20, 30, 40, 50];
            let y: u64[] = x.slice(1..4);

            // Slice are connected
            assert(is_same_ptr(y[0], x[1]));
            y.push(60);
            assert(x.len() == 5);
            assert(!is_same_ptr(y[3], x[4]));

            y.push(x[4]);
            assert(!is_same_ptr(y[4], x[4]));

            return y[0] + y[1] + y[2]
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(90))
    );
}

#[test]
fn test_recursive_call() {
    let code = r#"
        fn fib(n: u64) -> u64 {
            if n == 0 {
                return 0
            } else if n == 1 {
                return 1
            }

            return fib(n - 1) + fib(n - 2)
        }

        entry main() {
            return fib(10)
        }
    "#;

    assert_eq!(
        run_code_id(code, 1),
        Primitive::Integer(PrimitiveInteger::U64(55))
    );
}

#[test]
fn test_const() {
    let code = r#"
        const X: u64 = 10;

        entry main() {
            return X
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_const_add() {
    let code = r#"
        const ZERO: u64 = 0
        const HELLO_WORLD: string = "Hello World"

        entry main() {
            let message: string = HELLO_WORLD + " " + ZERO
            return message.len() as u64
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(13))
    );
}

#[test]
fn test_optional_cast() {
    let code = r#"
        struct Test { value: u64 }
        entry main() {
            let x: optional<Test> = Test { value: 10 };
            let y: optional<u64> = x.unwrap().value;
            let v: u64 = y.unwrap();
            return v
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_optional_unwrap_or() {
    let code = r#"
        entry main() {
            let x: optional<u8> = null;
            return x.unwrap_or(10u8) as u64
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_div_by_zero() {
    let code = r#"
        entry main() {
            let x: u64 = 10;
            let y: u64 = 0;
            return x / y
        }
    "#;

    assert!(
        matches!(
            try_run_code(code, 0),
            Err(VMError::DivisionByZero)
        )
    );
}

#[test]
fn test_path() {
    let code = r#"
        struct Value {
            value: string
        }

        fn (v Value) my_value() -> string {
            return v.value
        }

        struct Message {
            value: Value
        }

        fn (m Message) to_string() -> string {
            return m.value.value
        }

        entry main() {
            let message: Message = Message { value: Value { value: "Hello World!" } }
            assert(message.to_string() == "Hello World!")
            message.value.value += " from path"
            assert(message.to_string() == "Hello World! from path")
            return 0
        }
    "#;

    assert_eq!(
        run_code_id(code, 2),
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
}

// #[track_caller]
// fn test_code_expect_return_with_env(code: &str, expected: u64, env: EnvironmentBuilder) {
//     assert_eq!(test_code_expect_value_with_env(env, &Signature::new("main".to_string(), None, Vec::new()), code).to_u64().unwrap(), expected);
// }

#[test]
fn test_self_assign() {
    // For mutability check, we must be sure to be able to use the same variable
    test_code_expect_return("entry main() { let a: u64 = 10; a = a; return a; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { let a: u64 = 10; a = a + a; return a; }", Primitive::Integer(PrimitiveInteger::U64(20)));
}

#[test]
fn test_op_assignation() {
    test_code_expect_return("entry main() { let a: u64 = 10; a += 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(20)));
    test_code_expect_return("entry main() { let a: u64 = 10; a -= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: u64 = 10; a *= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(100)));
    test_code_expect_return("entry main() { let a: u64 = 10; a /= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { let a: u64 = 10; a %= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(0)));

    // TODO: fix this, not sure why it's an outlier, parsing succeeds but VM fails. Could be bad error handling in the parser too
    test_code_expect_return("entry main() { let a: u64 = 10; a &= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    
    test_code_expect_return("entry main() { let a: u64 = 10; a |= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { let a: u64 = 10; a ^= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: u64 = 10; a <<= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(10240)));
    test_code_expect_return("entry main() { let a: u64 = 10; a >>= 10; return a; }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_op_bool_assignation() {
    test_code_expect_return("entry main() { let a: bool = true; a = a && true; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { let a: bool = true; a = a && false; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: bool = true; a = a || false; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { let a: bool = true; a = a || true; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));

    // TODO fix the 4 below, parsing succeeds but VM fails. Could be bad error handling in the parser too
    // |=
    test_code_expect_return("entry main() { let a: bool = false; a |= true; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { let a: bool = false; a |= false; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    // &=
    test_code_expect_return("entry main() { let a: bool = true; a &= true; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { let a: bool = true; a &= false; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_op_and() {
    // No call shouldn't be called
    let code = r#"
        fn no_call() -> bool { 
            return panic('should not call') 
        } 
        entry main() { 
            return (false && no_call()) as u64; 
        }
    "#;
    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(0)), 1);
    // Both should be called
    test_code_expect_return("entry main() { return (true && true) as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { return (false && false) as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_op_or() {
    // No call shouldn't be called
    let code = r#"
        fn no_call() -> bool { 
            return panic('should not call') 
        } 
        entry main() { 
            return (true || no_call()) as u64; 
        }
    "#;
    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(1)), 1);
    // Both are called
    test_code_expect_return("entry main() { return (false || true) as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    // Both are called but none are true
    test_code_expect_return("entry main() { return (false || false) as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_optional() {
    test_code_expect_return("entry main() { let a: u64[] = []; return a.first().unwrap_or(777); }", Primitive::Integer(PrimitiveInteger::U64(777)));
}

#[test]
fn test_number_operations() {
    test_code_expect_return("entry main() { return 10; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { return 10 + 10; }", Primitive::Integer(PrimitiveInteger::U64(20)));
    test_code_expect_return("entry main() { return 10 - 10; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { return 10 * 10; }", Primitive::Integer(PrimitiveInteger::U64(100)));
    test_code_expect_return("entry main() { return 10 / 10; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { return 10 % 10; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { return (10 == 10) as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { return (10 != 10) as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { return (10 > 10) as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { return (10 >= 10) as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { return (10 < 10) as u64; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { return (10 <= 10) as u64; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { return 10 & 10; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { return 10 | 10; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { return 10 ^ 10; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { return 10 << 10; }", Primitive::Integer(PrimitiveInteger::U64(10240)));
    test_code_expect_return("entry main() { return 10 >> 10; }", Primitive::Integer(PrimitiveInteger::U64(0)));

    test_code_expect_return("entry main() { return 10 + 10 * 10; }", Primitive::Integer(PrimitiveInteger::U64(110)));
    test_code_expect_return("entry main() { return (10 + 10) * 10; }", Primitive::Integer(PrimitiveInteger::U64(200)));
}

#[test]
fn test_u128() {
    test_code_expect_return("entry main() { let j: u128 = 10; j = 2_u128 + j; return j as u64; }", Primitive::Integer(PrimitiveInteger::U64(12)));
    test_code_expect_return("entry main() { let j: u128 = 10; j = ((2_u128 + j) * (3_u128 + j) * (4_u128 + j)); return j as u64; }", Primitive::Integer(PrimitiveInteger::U64(2184)));
}

#[test]
fn test_array_all() {
    test_code_expect_return("entry main() { let a: u64[] = [1]; let b: u32 = 0; return a[b]; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_id_expect_return("fn test() -> u64[] { return [0, 1, 2]; } entry main() { let b: u32 = 0; return test()[b]; }", Primitive::Integer(PrimitiveInteger::U64(0)), 1);

    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; return a[0]; }", Primitive::Integer(PrimitiveInteger::U64(1)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; return a[1]; }", Primitive::Integer(PrimitiveInteger::U64(2)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; return a[2]; }", Primitive::Integer(PrimitiveInteger::U64(3)));

    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; return a[0] + a[1] + a[2]; }", Primitive::Integer(PrimitiveInteger::U64(6)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; a[0] = 10; return a[0]; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; a[0] = 10; return a[1]; }", Primitive::Integer(PrimitiveInteger::U64(2)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; a[0] = 10; return a[2]; }", Primitive::Integer(PrimitiveInteger::U64(3)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; a[0] = 10; return a[0] + a[1] + a[2]; }", Primitive::Integer(PrimitiveInteger::U64(15)));

    // Push
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; a.push(10); return a[3]; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; let v: u64 = 10; a.push(v); return a[0] + a[1] + a[2] + a[3]; }", Primitive::Integer(PrimitiveInteger::U64(16)));
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; let b: u64[] = []; let v: u64 = 10; b.push(10); a.push(b[0]); return a[0] + a[1] + a[2] + a[3]; }", Primitive::Integer(PrimitiveInteger::U64(16)));

    // Pop
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; a.pop(); return a.len() as u64; }", Primitive::Integer(PrimitiveInteger::U64(2)));
}

#[test]
fn test_number_operations_priority() {
    test_code_expect_return("entry main() { return 10 + 10 * 10; }", Primitive::Integer(PrimitiveInteger::U64(110)));
    test_code_expect_return("entry main() { return (10 + 10) * 10; }", Primitive::Integer(PrimitiveInteger::U64(200)));

    test_code_expect_return("entry main() { return 10 + 10 / 5 + 3; }", Primitive::Integer(PrimitiveInteger::U64(15)));
    test_code_expect_return("entry main() { return 10 + 10 / 5 * 3; }", Primitive::Integer(PrimitiveInteger::U64(16)));
    test_code_expect_return("entry main() { return 10 + 10 / 5 + 3 * 10; }", Primitive::Integer(PrimitiveInteger::U64(42)));
}

#[test]
fn test_basic_function_call() {
    test_code_id_expect_return("fn add(a: u64, b: u64) -> u64 { return a + b; } entry main() { return add(10, 10); }", Primitive::Integer(PrimitiveInteger::U64(20)), 1);
    test_code_id_expect_return("fn add(a: u64, b: u64) -> u64 { return a + b; } entry main() { return add(10, add(10, 10)); }", Primitive::Integer(PrimitiveInteger::U64(30)), 1);

    // With variable
    test_code_id_expect_return("fn add(a: u64, b: u64) -> u64 { return a + b; } entry main() { let a: u64 = 10; return add(a, 10); }", Primitive::Integer(PrimitiveInteger::U64(20)), 1);
    test_code_id_expect_return("fn add(a: u64, b: u64) -> u64 { return a + b; } entry main() { let a: u64 = 10; return add(a, add(10, 10)); }", Primitive::Integer(PrimitiveInteger::U64(30)), 1);
}

#[test]
fn test_function_call_on_value() {
    let code = r#"
        struct Test { a: u64 } 
        fn (v Test) add(b: u64) -> u64 { 
            return v.a + b; 
        } 
        entry main() { 
            let t: Test = Test {a: 10}; 
            return t.add(10); 
        }
    "#;
    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(20)), 1);

    let code = r#"
        struct Test { a: u64 } 
        fn (v Test) add(b: u64) -> u64 { 
            return v.a + b; 
        } 
        entry main() { 
            let t: Test = Test {a: 10}; 
            return t.add(t.add(10)); 
        }
    "#;
    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(30)), 1);

    let code = r#"
        struct Test { a: u64 } 
        fn (v Test) add(b: u64) { 
            v.a += b; 
        } 
        entry main() { 
            let t: Test = Test {a: 10}; 
            t.add(10); 
            return t.a 
        }
    "#;
    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(20)), 1);
}

#[test]
fn test_casting() {

    // Auto casting
    test_code_expect_return("fn main() -> u8 { return 10; }", Primitive::Integer(PrimitiveInteger::U8(10)));
    test_code_expect_return("fn main() -> u16 { return 10; }", Primitive::Integer(PrimitiveInteger::U16(10)));
    test_code_expect_return("fn main() -> u32 { return 10; }", Primitive::Integer(PrimitiveInteger::U32(10)));
    test_code_expect_return("fn main() -> u64 { return 10; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("fn main() -> u128 { return 10; }", Primitive::Integer(PrimitiveInteger::U128(10)));

    // Explicit casting
    test_code_expect_return("fn main() -> u8 { let a: u64 = 10; return a as u8; }", Primitive::Integer(PrimitiveInteger::U8(10)));
    test_code_expect_return("fn main() -> u16 { let a: u64 = 10; return a as u16; }", Primitive::Integer(PrimitiveInteger::U16(10)));
    test_code_expect_return("fn main() -> u32 { let a: u64 = 10; return a as u32; }", Primitive::Integer(PrimitiveInteger::U32(10)));
    test_code_expect_return("fn main() -> u64 { let a: u32 = 10; return a as u64; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("fn main() -> u128 { let a: u64 = 10; return a as u128; }", Primitive::Integer(PrimitiveInteger::U128(10)));

    let code = r#"
        fn add(left: u64, right: u64) -> u64 {
            return left + right;
        }

        entry main() {
            let a: u8 = 10;
            let b: u8 = 20;
            return add(a as u64, b as u64);
        }
    "#;
    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(30)), 1);

    let code = r#"entry main() {
        let a: u8 = 10;
        let b: u8 = 20;
        return a as u64 + b as u64;
    }"#;
    test_code_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_string_number_concatenation() {
    test_code_expect_return("fn main() -> string { return (\"hello world\" + 10); }", Primitive::String("hello world10".to_string()));
    test_code_expect_return("fn main() -> string { return (10 + \"hello world\"); }", Primitive::String("10hello world".to_string()));
    test_code_expect_return("fn main() -> string { return (10 + \"hello world\" + 10); }", Primitive::String("10hello world10".to_string()));

    // With variables
    test_code_expect_return("fn main() -> string { let a: u64 = 10; return (\"hello world\" + a); }", Primitive::String("hello world10".to_string()));
    test_code_expect_return("fn main() -> string { let a: u64 = 10; return (a + \"hello world\"); }", Primitive::String("10hello world".to_string()));
    test_code_expect_return("fn main() -> string { let a: u64 = 10; return (a + \"hello world\" + a); }", Primitive::String("10hello world10".to_string()));
}

#[test]
fn test_negative_bool() {
    test_code_expect_return("fn main() -> bool { return !false; }", Primitive::Boolean(true));
    test_code_expect_return("fn main() -> bool { return !true; }", Primitive::Boolean(false));
    test_code_expect_return("fn main() -> bool { let add: bool = true; add = !add; return add; }", Primitive::Boolean(false));
}

#[test]
fn test_foreach() {
    test_code_expect_return("entry main() { let a: u64[] = [1, 2, 3]; let sum: u64 = 0; foreach i in a { sum += i; } return sum; }", Primitive::Integer(PrimitiveInteger::U64(6)));
}

#[test]
fn test_while() {
    test_code_expect_return("entry main() { let a: u64 = 0; while a < 10 { a += 1; } return a; }", Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_for() {
    test_code_expect_return("entry main() { let a: u64 = 1; for i: u64 = 0; i < 10; i += 1 { a *= 2; } return a; }", Primitive::Integer(PrimitiveInteger::U64(1024)));
}

#[test]
fn test_break() {
    test_code_expect_return("entry main() { let a: u64 = 0; while a < 10 { a += 1; if a == 5 { break; } } return a; }", Primitive::Integer(PrimitiveInteger::U64(5)));
}

#[test]
fn test_continue() {
    test_code_expect_return("entry main() { let i: u64 = 0; let a: u64 = 1; while i < 10 { i += 1; if i == 5 { continue; } a *= 2; } return a; }", Primitive::Integer(PrimitiveInteger::U64(512)));
}

#[test]
fn test_string_equals() {
    test_code_expect_return("fn main() -> bool { return \"test\" == 'test'; }", Primitive::Boolean(true));
    test_code_expect_return("fn main() -> bool { return \"test\" == \"test2\"; }", Primitive::Boolean(false));
}

#[test]
fn test_ternary() {
    test_code_expect_return("entry main() { let a: u64 = 10; return a == 10 ? 0 : 1; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: u64 = 0; return (a == 10) ? 1 : 0; }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: u64 = 0; let b: u64 = 0; a = (b == 0) ? 1 : b; return 0; }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_if() {
    test_code_expect_return("entry main() { let a: u64 = 10; if a == 10 { return 0; } else { return 1; } }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: u64 = 10; if a == 0 { return 1; } else { return 0; } }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_nested_if() {
    test_code_expect_return(
        "entry main() {
            let a: u64 = 10;
            if a > 0 {
                if a == 10 { return 10; }
                else { return 0; }
            } else {
                return 0;
            }
        }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { let a: u64 = 10; if a != 0 { if a == 10 { return 0; } else { return 11; } } return 999; }", Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_else_if() {
    test_code_expect_return("entry main() { let a: u64 = 10; if a == 10 { return 10; } else if a == 0 { return 0; } else { return 1; } }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("entry main() { let a: u64 = 0; if a == 10 { return 10; } else if a == 0 { return 0; } else { return 1; } }", Primitive::Integer(PrimitiveInteger::U64(0)));
    test_code_expect_return("entry main() { let a: u64 = 1; if a == 10 { return 10; } else if a == 0 { return 0; } else { return 1; } }", Primitive::Integer(PrimitiveInteger::U64(1)));
}

// TODO: figure out how to do this without the interpreter crate
// #[test]
// fn test_struct_from_env() {
//     let mut env = EnvironmentBuilder::default();
//     env.register_structure("Test", vec![("a", Type::U64)]);
//     test_code_expect_return_with_env("entry main() { let t: Test = Test { a: 10 }; return t.a; }", 10, env);
// }

#[test]
fn test_struct() {
    test_code_expect_return("struct Test { a: u64 } entry main() { let t: Test = Test { a: 10 }; return t.a; }", Primitive::Integer(PrimitiveInteger::U64(10)));
    test_code_expect_return("struct Test { a: u64 } entry main() { let t: Test = Test { a: 10 }; t.a = 20; return t.a; }", Primitive::Integer(PrimitiveInteger::U64(20)));
}

#[test]
fn test_self_reference() {
    let code = r#"
        entry main() {
            let a: u8 = 100;
            let b: u64 = a.checked_add(a).unwrap() as u64;
            return b
        }
    "#;

    test_code_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(200)));
}

#[test]
fn test_self_reference_declared() {
    let code = r#"
        struct Test {
            a: u8
        }

        fn (t Test) checked_add(v: Test) -> u64 {
            return (t.a + v.a) as u64
        }

        entry main() {
            let t: Test = Test { a: 100 };
            return t.checked_add(t)
        }
    "#;

    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(200)), 1);
}

#[test]
fn test_self_reference_declared_2() {
    let code = r#"
        struct Test {
            a: u64
        }

        fn (t Test) checked_add(v: u64) -> u64 {
            return t.a + v
        }

        entry main() {
            let t: Test = Test { a: 100 };
            return t.checked_add(t.a)
        }
    "#;

    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(200)), 1);
}

#[test]
fn test_self_reference_declared_inside() {
    let code = r#"
        struct Test {
            a: u64,
            b: u64
        }

        fn (t Test) checked_add(o: Test) -> u64 {
            t.a = (t.a + o.a);
            return t.a + o.a
        }

        entry main() {
            let t: Test = Test { a: 100, b: 0 };
            t.b = t.a;
            let b: Test = t;
            return t.checked_add(b)
        }
    "#;

    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(400)), 1);
}

#[test]
fn test_self_reference_declared_no_instance() {
    let code = r#"
        struct Test {
            a: u64,
            b: u64
        }

        fn checked_add(t: Test) -> u64 {
            return t.a + t.b
        }

        entry main() {
            let t: Test = Test { a: 100, b: 0 };
            t.b = t.a;
            return checked_add(t)
        }
    "#;

    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(200)), 1);
}

#[test]
fn test_function_nested() {
    let code = r#"
        fn add2(a: u32, b: u32) -> u32 {
            return a + b;
        }

        fn add(a: u32, b: u32) -> u32 {
            return add2(a, b);
        }

        entry main() {
            let c: u32 = add(1, 2);
            return 0;
        }
    "#;

    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(0)), 2);
}

#[test]
fn test_self_reference_owned_with_inner_ref() {
    let code = r#"
        struct Test {
            a: u8
        }

        fn (t Test) checked_add(v: Test) -> u64 {
            return t.a.checked_add(v.a).unwrap() as u64
        }

        entry main() {
            let b: u8[] = [100];
            let t: Test = Test { a: b[0] };
            t.a = 50;
            assert(b[0] == 100);
            return t.checked_add(t)
        }
    "#;

    test_code_id_expect_return(code, Primitive::Integer(PrimitiveInteger::U64(100)), 1);
}

#[test]
fn test_optional_expect() {
    assert!(
        matches!(
            try_run_code("entry main() { let a: optional<u64> = null; return a.expect('a valid value'); }", 0),
            Err(VMError::EnvironmentError(EnvironmentError::Expect(_)))
        )
    );
}

#[test]
fn test_opaque_fn_call() {
    #[derive(Debug, Clone, PartialEq, Eq, Hash, Opaque)]
    #[opaque(eq, hash)]
    struct Foo;

    let mut env = EnvironmentBuilder::default();
    let ty = Type::Opaque(env.register_opaque::<Foo>("Foo", true));

    env.register_native_function("foo", None, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| {
        Ok(SysCallResult::Return(RuntimeValue::Opaque(Foo.into()).into()))
    }) }, 0, Some(ty.clone()));

    env.register_native_function("call", Some(ty), vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| {
        Ok(SysCallResult::Return(Primitive::Integer(PrimitiveInteger::U64(0)).into()))
    }) }, 0, Some(Type::U64));

    let code = r#"
        entry main() {
            let foo: Foo = foo();
            return foo.call()
        }
    "#;

    let (module, env) = prepare_module_with(code, env);

    assert_eq!(
        run_internal(module, &env, 0).unwrap(),
        Primitive::Integer(PrimitiveInteger::U64(0))
    );
}

#[test]
fn test_map_constructor_rejects_non_hashable_opaque_key() {
    let mut env = EnvironmentBuilder::default();
    let ty = Type::Opaque(env.register_opaque::<NonHashableOpaque>("NonHashableOpaque", true));

    env.register_native_function("non_hashable", None, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| {
        Ok(SysCallResult::Return(RuntimeValue::Opaque(NonHashableOpaque.into()).into()))
    }) }, 0, Some(ty));

    let code = r#"
        entry main() {
            let key: NonHashableOpaque = non_hashable();
            let _: map<NonHashableOpaque, u64> = { key: 1u64 };
            return 0
        }
    "#;

    let (module, env) = prepare_module_with(code, env);
    let result = run_internal(module, &env, 0);
    assert!(matches!(result, Err(VMError::EnvironmentError(EnvironmentError::InvalidKeyType))));
}

#[test]
fn test_map_insert_rejects_non_hashable_opaque_key() {
    let mut env = EnvironmentBuilder::default();
    let ty = Type::Opaque(env.register_opaque::<NonHashableOpaque>("NonHashableOpaque", true));

    env.register_native_function("non_hashable", None, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| {
        Ok(SysCallResult::Return(RuntimeValue::Opaque(NonHashableOpaque.into()).into()))
    }) }, 0, Some(ty));

    let code = r#"
        entry main() {
            let map: map<NonHashableOpaque, u64> = {};
            map.insert(non_hashable(), 1u64);
            return 0
        }
    "#;

    let (module, env) = prepare_module_with(code, env);
    let result = run_internal(module, &env, 0);
    assert!(matches!(result, Err(VMError::EnvironmentError(EnvironmentError::InvalidKeyType))));
}

#[derive(Debug, Clone, DynType)]
struct CapabilityValue {
    hash: bool,
    eq: bool,
    hash_cost: u64,
    eq_cost: u64,
}

impl JSONHelper for CapabilityValue {}

impl Opaque for CapabilityValue {
    fn clone_box(&self) -> Box<dyn Opaque> {
        Box::new(self.clone())
    }
}

impl OpaqueValue for CapabilityValue {
    fn as_hashable(&self) -> Option<&dyn DynHash> {
        self.hash.then_some(self)
    }

    fn as_eq(&self) -> Option<&dyn DynEq> {
        self.eq.then_some(self)
    }

    fn pre_hash_cost(&self, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        context.increase_gas_usage(self.hash_cost).map_err(ValueError::from)
    }

    fn pre_eq_cost(&self, context: &mut VMContext<'_, '_>) -> Result<(), ValueError> {
        context.increase_gas_usage(self.eq_cost).map_err(ValueError::from)
    }
}

impl DynHash for CapabilityValue {
    fn dyn_hash(&self, state: &mut dyn Hasher) {
        assert!(self.hash);
        state.write_u8(self.hash as u8);
        state.write_u8(self.eq as u8);
    }
}

impl DynEq for CapabilityValue {
    fn is_equal(&self, other: &dyn DynEq) -> bool {
        assert!(self.eq);
        other.as_any().downcast_ref::<Self>()
            .is_some_and(|other| self.hash == other.hash && self.eq == other.eq)
    }
}

fn capability_environment() -> EnvironmentBuilder<'static, ()> {
    let mut env = EnvironmentBuilder::default();
    let ty = Type::Opaque(env.register_opaque::<CapabilityValue>("CapabilityValue", true));
    env.register_native_function("capability", None, vec![("hash", Type::Bool), ("eq", Type::Bool)], unsafe {
        FunctionHandler::sync_unchecked(|_, params, _, _, heap| {
            let hash = params[0].as_bool(heap)?;
            let eq = params[1].as_bool(heap)?;
            Ok(SysCallResult::Return(CapabilityValue { hash, eq, hash_cost: 0, eq_cost: 0 }.into()))
        })
    }, 0, Some(ty.clone()));
    env.register_native_function("charged", None, vec![("hash_cost", Type::U64), ("eq_cost", Type::U64)], unsafe {
        FunctionHandler::sync_unchecked(|_, params, _, _, heap| {
            let hash_cost = params[0].as_u64(heap)?;
            let eq_cost = params[1].as_u64(heap)?;
            Ok(SysCallResult::Return(CapabilityValue { hash: true, eq: true, hash_cost, eq_cost }.into()))
        })
    }, 0, Some(ty));
    env
}

#[test]
fn test_dynamic_operations_charge_vm_gas_and_propagate_exhaustion() {
    fn execute(code: &str, limit: u64) -> (Result<OwnedValue, VMError>, u64) {
        let (module, env) = prepare_module_with(code, capability_environment());
        let mut vm = VM::default();
        vm.append_module(ModuleMetadata {
            module: (&module).into(),
            environment: (&env).into(),
            metadata: (&()).into(),
        }).unwrap();
        vm.invoke_entry_chunk(0).unwrap();
        vm.context_mut().set_gas_limit(limit);
        let result = vm.run_blocking();
        (result, vm.context().current_gas_usage())
    }

    // Compare each program to the identical bytecode with zero-cost adapters.
    // Each map hash corresponds to one query-key equality charge.
    for (operation, hashes, other_eq_charges) in [
        ("let values: CapabilityValue[] = [value, value]; assert(values.contains(value));", 0, 2),
        ("let values: CapabilityValue[][] = [[value]]; assert(values.contains([value]));", 0, 2),
        ("let values: CapabilityValue[] = [value, value]; assert(values.index_of(value).unwrap() == 0u32);", 0, 2),
        ("assert(value == value);", 0, 2),
        ("assert(!(value != value));", 0, 2),
        ("let map: map<CapabilityValue, u64> = { value: 1u64 };", 1, 0),
        ("let map: map<CapabilityValue[], u64> = { [value]: 1u64 }; assert(map.get([value]).unwrap() == 1u64);", 2, 1),
        ("let map: map<CapabilityValue, u64> = {}; map.insert(value, 1u64); assert(map.contains_key(value));", 2, 1),
        ("let map: map<CapabilityValue, u64> = { value: 1u64 }; assert(map.insert(value, 2u64).unwrap() == 1u64);", 2, 1),
        ("let map: map<CapabilityValue, u64> = { value: 1u64 }; assert(map.get(value).unwrap() == 1u64);", 2, 1),
        ("let map: map<CapabilityValue, u64> = { value: 1u64 }; assert(map.shift_remove(value).unwrap() == 1u64);", 2, 1),
        ("let map: map<CapabilityValue, u64> = { value: 1u64 }; assert(map.swap_remove(value).unwrap() == 1u64);", 2, 1),
        ("let a: map<CapabilityValue, CapabilityValue> = { value: value }; let b: map<CapabilityValue, CapabilityValue> = { value: value }; assert(a == b);", 2, 4),
    ] {
        let code = |hash_cost, eq_cost| format!("entry main() {{ let value: CapabilityValue = charged({hash_cost}u64, {eq_cost}u64); {operation} return 0 }}");
        let (baseline, baseline_gas) = execute(&code(0, 0), u64::MAX);
        baseline.unwrap();
        let (result, gas) = execute(&code(7, 11), u64::MAX);
        result.unwrap();
        assert_eq!(gas - baseline_gas, hashes * 7 + (hashes + other_eq_charges) * 11, "{operation}");

        // The ordinary execution fits comfortably; the opaque operation itself
        // exceeds the remaining budget and must surface the VM gas error.
        let (result, used) = execute(&code(10_000, 10_000), baseline_gas + 1_000);
        assert!(matches!(result, Err(VMError::EnvironmentError(EnvironmentError::NotEnoughGas { .. }))), "{operation}: {result:?}");
        assert_eq!(used, baseline_gas + 1_000);
    }
}

#[test]
fn test_map_operations_require_dynamic_hash_and_equality() {
    for (hash, eq) in [(false, false), (true, false), (false, true)] {
        let key = format!("capability({hash}, {eq})");
        for operation in [
            format!("let _: map<CapabilityValue, u64> = {{ {key}: 1u64 }};"),
            format!("let _: map<CapabilityValue[], u64> = {{ [{key}]: 1u64 }};"),
            format!("map.insert({key}, 1u64);"),
            format!("map.get({key});"),
            format!("map.contains_key({key});"),
            format!("map.shift_remove({key});"),
            format!("map.swap_remove({key});"),
        ] {
            let code = format!("entry main() {{ let map: map<CapabilityValue, u64> = {{}}; {operation} return 0 }}");
            let (module, env) = prepare_module_with(&code, capability_environment());
            assert!(matches!(run_internal(module, &env, 0),
                Err(VMError::EnvironmentError(EnvironmentError::InvalidKeyType))), "{operation}");
        }
    }

    let code = r#"
        entry main() {
            let map: map<CapabilityValue, u64> = { capability(true, true): 1u64 };
            assert(map.contains_key(capability(true, true)));
            assert(map.insert(capability(true, true), 2u64).unwrap() == 1u64);
            assert(map.get(capability(true, true)).unwrap() == 2u64);
            assert(map.shift_remove(capability(true, true)).unwrap() == 2u64);
            map.insert(capability(true, true), 3u64);
            return map.swap_remove(capability(true, true)).unwrap()
        }
    "#;
    let (module, env) = prepare_module_with(code, capability_environment());
    assert_eq!(run_internal(module, &env, 0).unwrap(), PrimitiveInteger::U64(3).into());
}

#[test]
fn test_array_search_checks_dynamic_equality_when_comparing() {
    for method in ["contains", "index_of"] {
        for operation in [
            format!("let values: CapabilityValue[] = [capability(true, true)]; values.{method}(capability(true, false));"),
            format!("let values: CapabilityValue[][] = [[capability(true, true)]]; values.{method}([capability(true, false)]);"),
        ] {
            let code = format!("entry main() {{ {operation} return 0 }}");
            let (module, env) = prepare_module_with(&code, capability_environment());
            assert!(matches!(run_internal(module, &env, 0),
                Err(VMError::EnvironmentError(EnvironmentError::ValueError(ValueError::EqualityNotSupported)))), "{operation}");
        }
    }

    // Equality-only values remain valid for searches, including nested arrays.
    let code = r#"
        entry main() {
            let empty: CapabilityValue[] = [];
            assert(!empty.contains(capability(true, false)));
            assert(empty.index_of(capability(true, false)).is_none());
            let values: CapabilityValue[] = [capability(false, true)];
            assert(values.contains(capability(false, true)));
            assert(values.index_of(capability(false, true)).unwrap() == 0u32);
            let nested: CapabilityValue[][] = [values];
            let different_length: CapabilityValue[] = [capability(true, false), capability(true, false)];
            assert(!nested.contains(different_length));
            assert(nested.index_of(different_length).is_none());
            assert(nested.contains([capability(false, true)]));
            let short_circuit: CapabilityValue[] = [capability(true, true), capability(true, false)];
            assert(short_circuit.contains(capability(true, true)));
            assert(short_circuit.index_of(capability(true, true)).unwrap() == 0u32);
            return nested.index_of([capability(false, true)]).unwrap() as u64
        }
    "#;
    let (module, env) = prepare_module_with(code, capability_environment());
    assert_eq!(run_internal(module, &env, 0).unwrap(), PrimitiveInteger::U64(0).into());
}

#[test]
fn test_shadow_variable() {
    let code = r#"
        entry main() {
            let a: u64 = 10;
            let a: u64 = 20;
            return a
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(20))
    );
}

#[test]
fn test_null_as_return() {
    let code = r#"
        fn test() -> optional<u64> {
            return null
        }

        entry main() {
            let a: optional<u64> = test();
            return a.unwrap_or(10)
        }
    "#;

    assert_eq!(
        run_code_id(code, 1),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_fn_call_with_optional_params() {
    let code = r#"
        fn test(a: optional<u64>) -> u64 {
            return a.unwrap_or(10)
        }

        entry main() {
            return test(5u64)
        }
    "#;

    assert_eq!(
        run_code_id(code, 1),
        Primitive::Integer(PrimitiveInteger::U64(5))
    );
}

#[test]
fn test_fn_params_immutable() {
    let code = r#"
        fn test(a: optional<u64>, v: string, arr: u64[]) {
            a = null;
            v = "zzzz";
            arr[0] = 1;
        }

        entry main() {
            let a: optional<u64> = 1000;
            let v: string = "aaa";
            let arr: u64[] = [0];

            test(a, v, arr);
            assert(v == "aaa");
            // Inner mutability is allowed
            assert(arr[0] == 1);

            return a.unwrap()
        }
    "#;

    assert_eq!(
        run_code_id(code, 1),
        Primitive::Integer(PrimitiveInteger::U64(1000))
    );
}

#[test]
fn test_types_compatibility() {
    #[derive(Debug, PartialEq, Eq, Hash, Clone, Opaque)]
    #[opaque(name = "Dummy", eq, hash, size = 0)]
    struct DummyOpaque;

    let mut env = EnvironmentBuilder::default();
    let ty  = Type::Opaque(env.register_opaque::<DummyOpaque>("Dummy", true));
    env.register_native_function("test", None, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| Ok(SysCallResult::Return(RuntimeValue::Opaque(OpaqueWrapper::new(DummyOpaque).into()).into()))) }, 0, Some(Type::Any));
    env.register_native_function("a", Some(ty), vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| Ok(SysCallResult::Return(Primitive::Integer(PrimitiveInteger::U64(0)).into()))) }, 0, Some(Type::Any));
    env.register_static_function("static", Type::Bool, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| Ok(SysCallResult::Return(Primitive::Null.into()))) }, 0, Some(Type::Optional(Box::new(Type::Bool))));

    let (module, env) = prepare_module_with("
    struct Foo {
        dummy: optional<Dummy>
    }

    entry main() {
        let m: map<optional<optional<Foo>>, u64> = {
            null: 0
        };
        let _: map<optional<optional<Foo>>, u64> = {
            Foo {
                dummy: null
            }: 0
        };

        let _: u64 = (test() as Dummy).a();

        let foo: Foo = Foo {
            dummy: test()
        };
        let dummy: Dummy = test();
        foo.dummy = dummy;

        let _: optional<bool> = bool::static();

        return 0
    }", env);
    run_internal(module, &env, 0).unwrap();
}

#[test]
fn test_sqrt() {
    fn check_sqrt(val: &str, expected: Primitive) {
        let code = format!("entry main() {{ return {}; }}", val);
        test_code_expect_return(&code, expected);
    }

    // Test u64 cases - more comprehensive as it's the most common type
    let u64_cases = vec![
        ("0u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(0))),
        ("1u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(1))),
        ("4u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(2))),
        ("9u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(3))),
        // Non-perfect squares
        ("2u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(1))),
        ("3u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(1))),
        ("10u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(3))),
        ("99u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(9))),
        // Edge cases around powers of 2
        ("255u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(15))),
        ("256u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(16))),
        ("257u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(16))),
        // Larger numbers
        ("65535u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(255))),
        ("1000000u64.sqrt()", Primitive::Integer(PrimitiveInteger::U64(1000))),
    ];

    for (expr, expected) in u64_cases {
        check_sqrt(expr, expected);
    }

    // Test with other integer types - fewer cases per type, but check their MAX values
    // u8 tests - always cast to u64 for return
    check_sqrt("0u8.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(0)));
    check_sqrt("7u8.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(2)));
    check_sqrt("u8::MAX.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(15))); // sqrt(255) = 15.96... -> 15

    // u16 tests - always cast to u64 for return
    check_sqrt("12u16.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(3)));
    check_sqrt("u16::MAX.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(255))); // sqrt(65535) = 255.99... -> 255

    // u32 tests - always cast to u64 for return
    check_sqrt("17u32.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(4)));
    check_sqrt("u32::MAX.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(65535))); // sqrt(2^32-1) = 65535.99... -> 65535
    
    // u128 tests - always cast to u64 for return
    check_sqrt("31u128.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(5)));
    check_sqrt("(u128::MAX.sqrt() > 0u128) as u64", Primitive::Integer(PrimitiveInteger::U64(1)));

    // U256 tests - focus on small cases and large values
    check_sqrt("0u256.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(0)));
    check_sqrt("9u256.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(3)));
    check_sqrt("10000u256.sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(100)));
    check_sqrt("(u256::MAX.sqrt() > 0u256) as u64", Primitive::Integer(PrimitiveInteger::U64(1)));
    
    // Test large powers
    check_sqrt("(2u256 ** 64u32).sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(4294967296))); // 2^32
    
    // Test non-perfect squares with U256
    check_sqrt("(2u256 ** 64u32 - 1u256).sqrt() as u64", Primitive::Integer(PrimitiveInteger::U64(4294967295))); // 2^32 - 1
}

#[test]
fn test_hook() {
    let code = r#"
        hook constructor() -> u64 {
            return 0;
        }

        entry main() {
            return 0;
        }
    "#;

    let mut env = EnvironmentBuilder::default();
    env.register_hook("constructor", vec![], Some(Type::U64));

    let (module, env) = prepare_module_with(code, env);
    assert_eq!(run_internal(module, &env, 0).unwrap(), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_hook_optional_struct_array() {
    let code = r#"
        struct Test {
            x: u32,
            y: u32,
        }

        hook constructor() -> u64 {
            let test_opt: optional<Test[]> = null
            return 0
        }
    "#;

    let mut env = EnvironmentBuilder::default();
    env.register_hook("constructor", vec![], Some(Type::U64));

    let (module, env) = prepare_module_with(code, env);
    assert_eq!(run_internal(module, &env, 0).unwrap(), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_tuples() {
    let code = r#"
        entry main() {
            let a: () = ();
            return 0;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));

    let code = r#"
        entry main() {
            let a: (u8, u16) = (44, 300);
            return 0;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));

    let code = r#"
        entry main() {
            let a: (u64, u64) = (1, 2);
            return a.0 + a.1;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(3)));

    let code = r#"
        fn tuples() -> (u8, u64, u64) {
            return (1, 2, 3);
        }
        entry main() {
            let a: (u8, u64, u64) = tuples();
            assert(a.0 == 1);
            assert(a.1 == 2);
            assert(a.2 == 3);

            return a.0 as u64 + a.1 + a.2;
        }
    "#;
    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(6)));

    let code = r#"
        entry main() {
            let (a, b, c): (u64, u64, u64) = (1, 2, 3);

            assert(a == 1);
            assert(b == 2);
            assert(c == 3);

            return a + b + c;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(6)));

    let code = r#"
        entry main() {
            let (a, (b, c), d): (u64, (u64, u64), u64) = (1, (2, 3), 4);

            assert(a == 1);
            assert(b == 2);
            assert(c == 3);
            assert(d == 4);

            return a + b + c + d;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(10)));

    let code = r#"
        entry main() {
            let (a, _, d): (u64, (u64, u64), u64) = (1, (2, 3), 4);

            assert(a == 1);
            assert(d == 4);

            return 0;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));

    let code = r#"
        entry main() {
            let a: (u64, (u64, u64)) = (1, (2, 3));
            assert(a.1.0 == 2);

            return 0;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_clone() {
    let code = r#"
        entry main() {
            let a: u64 = 10;
            let b: u64 = a.clone();
            return b;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(10)));

    let code = r#"
        entry main() {
            let a: u64[][][][] = [[[[0]]]];
            let b: u64[][][][] = a.clone();

            a[0][0][0][0] = 2;
            assert(a[0][0][0][0] == 2);

            return b[0][0][0][0];
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_optional_assign() {
    let code = r#"
        fn test() -> optional<u64> {
            return 0
        }

        entry main() {
            let a: optional<u64> = test();
            a = null;
            a = 1;
            return a.unwrap();
        }
    "#;
    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_map_assign() {
    let code = r#"
        struct Foo {
            bar: map<string, u8>
        }

        entry main() {
            let foo: Foo = Foo {
                bar: {}
            }
            foo.bar = {}
            foo.bar = {
                "hello": 0
            }

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)))
}

#[test]
fn test_for_array_immutable() {
    let code = r#"
        entry main() {
            let a: u8[] = [0, 1, 2, 3, 4]
            foreach v in a {}

            return a.len() as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(5)));

    let code = r#"
        entry main() {
            let a: u8[] = [0, 1, 2, 3, 4]
            for i: u32 = 0; i < a.len(); i += 1 {
                println(a[i] ^ a[i])
            }

            return a.len() as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(5)));
}

#[test]
fn test_match() {
    let code = r#"
        entry main() {
            match 0 {
                n => panic("should not match default"),
                0..5 => return 0,
                1 => panic("should not match")
            };

            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));

    let code = r#"
        entry main() {
            match 99 {
                0 => panic("not 0"),
                1 => panic("not 1"),
                n => return n
            };

            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(99)));

    let code = r#"
        enum Foo {
            A,
            B
        }  

        entry main() {
            match Foo::A {
                Foo::A => return 0,
                Foo::B => panic("should not match")
            };

            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));

    let code = r#"
        enum Foo {
            A { value: u64 },
            B { value: u64 },
            C
        }

        entry main() {
            let v: Foo = Foo::A { value: 50 };
            match v {
                Foo::B { value } => panic("should not match"),
                Foo::A { value } => return 0,
                Foo::C => panic("should not match C"),
            };

            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_tuple_enum_variant() {
    // Test basic tuple-style enum variant
    let code = r#"
        enum Option {
            Some(u64),
            None
        }

        entry main() {
            let opt: Option = Option::Some(42);
            match opt {
                Option::Some(val) => return val,
                Option::None => return 0
            };
            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(42)));
}

#[test]
fn test_tuple_enum_variant_none() {
    let code = r#"
        enum Option {
            Some(u64),
            None
        }

        entry main() {
            let opt: Option = Option::None;
            match opt {
                Option::Some(val) => return val,
                Option::None => return 99
            };
            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(99)));
}

#[test]
fn test_tuple_enum_multiple_fields() {
    let code = r#"
        enum Either {
            Left(u64),
            Right(string, bool)
        }

        entry main() {
            let e: Either = Either::Right("hello", true);
            match e {
                Either::Left(val) => return 0,
                Either::Right(s, b) => {
                    if b {
                        return 42
                    }
                    return 1
                }
            };
            return 99
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(42)));
}

#[test]
fn test_generic_enum() {
    let code = r#"
        enum Result<T, E> {
            Ok(T),
            Err(E)
        }

        entry main() {
            let r: Result<u64, string> = Result<u64, string>::Ok(100);
            match r {
                Result::Ok(val) => return val,
                Result::Err(e) => return 0
            };
            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(100)));
}

#[test]
fn test_generic_enum_err() {
    let code = r#"
        enum Result<T, E> {
            Ok(T),
            Err(E)
        }

        entry main() {
            let r: Result<u64, string> = Result<u64, string>::Err("error");
            match r {
                Result::Ok(val) => return val,
                Result::Err(e) => return 999
            };
            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(999)));
}

#[test]
fn test_generic_enum_type_inference() {
    // Test that generic type can be inferred from usage
    let code = r#"
        enum Wrapper<T> {
            Value(T)
        }

        entry main() {
            let w = Wrapper::Value(55);
            match w {
                Wrapper::Value(v) => return v
            };
            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(55)));
}

#[test]
fn test_mixed_enum_variants() {
    // Test enum with both tuple and struct-style variants
    let code = r#"
        enum Mixed {
            Unit,
            Tuple(u64, bool),
            Struct { name: string, value: u64 }
        }

        entry main() {
            let m1: Mixed = Mixed::Tuple(10, true);
            let m2: Mixed = Mixed::Struct { name: "test", value: 20 };
            let m3: Mixed = Mixed::Unit;

            let sum: u64 = 0;

            match m1 {
                Mixed::Unit => {},
                Mixed::Tuple(n, b) => {
                    if b {
                        sum = sum + n
                    }
                },
                Mixed::Struct { name, value } => {}
            };

            match m2 {
                Mixed::Unit => {},
                Mixed::Tuple(n, b) => {},
                Mixed::Struct { name, value } => {
                    sum = sum + value
                }
            };

            match m3 {
                Mixed::Unit => {
                    sum = sum + 5
                },
                Mixed::Tuple(n, b) => {},
                Mixed::Struct { name, value } => {}
            };

            return sum
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(35))); // 10 + 20 + 5
}

#[test]
fn test_match_variant() {
    let code = r#"
        enum Foo {
            A { value: u64, second: u64 },
            B { value: u64 },
            C
        }

        entry main() {
            match Foo::A { value: 50, second: 3 } {
                Foo::B { value } => panic("should not match B"),
                Foo::A { value, second } => return value,
                _ => panic("should not match default")
            };

            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(50)));

        let code = r#"
        enum Foo {
            A { value: u64, second: u64 },
            B { value: u64 },
            C
        }

        entry main() {
            match Foo::C {
                Foo::B { value } => panic("should not match B"),
                Foo::A { value, second } => panic("should not match A")
                _ => return 0
            };

            return 1
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_match_exhaustive_enum() {
    // All variants covered
    let code = r#"
        enum Test {
            A,
            B,
            C
        }

        entry main() {
            let v: Test = Test::B;
            match v {
                Test::A => return 1,
                Test::B => return 2,
                Test::C => return 3
            };
            return 0
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(2)));
}

#[test]
fn test_match_exhaustive_enum_with_default() {
    // Default case covers the rest
    let code = r#"
        enum Test {
            A,
            B,
            C
        }

        entry main() {
            let v: Test = Test::C;
            match v {
                Test::A => return 1,
                _ => return 99
            };
            return 0
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(99)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_enum_missing_one() {
    // Missing variant C: should fail at parse time
    let code = r#"
        enum Test {
            A,
            B,
            C
        }

        entry main() {
            let v: Test = Test::A;
            match v {
                Test::A => return 1,
                Test::B => return 2
            };
            return 0
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_enum_missing_all_but_one() {
    // Only one variant covered out of three: should fail
    let code = r#"
        enum Test {
            A,
            B,
            C
        }

        entry main() {
            let v: Test = Test::A;
            match v {
                Test::A => return 1
            };
            return 0
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_duplicate_enum_variant() {
    // Duplicate variant A: should fail at parse time
    let code = r#"
        enum Test {
            A,
            B,
            C
        }

        entry main() {
            let v: Test = Test::A;
            match v {
                Test::A => return 1,
                Test::A => return 2,
                Test::B => return 3,
                Test::C => return 4
            };
            return 0
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_duplicate_default_case() {
    // Two default cases: should fail at parse time
    let code = r#"
        enum Test {
            A,
            B
        }

        entry main() {
            let v: Test = Test::A;
            match v {
                _ => return 1,
                _ => return 2
            };
            return 0
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_exhaustive_enum_with_fields() {
    // Enum with fields, all variants covered
    let code = r#"
        enum Result {
            Ok { value: u64 },
            Err { msg: string }
        }

        entry main() {
            let r: Result = Result::Ok { value: 42 };
            match r {
                Result::Ok { value } => return value,
                Result::Err { msg } => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(42)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_enum_with_fields() {
    // Enum with fields, missing one variant
    let code = r#"
        enum Result {
            Ok { value: u64 },
            Err { msg: string }
        }

        entry main() {
            let r: Result = Result::Ok { value: 42 };
            match r {
                Result::Ok { value } => return value
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_exhaustive_tuple_enum() {
    // Tuple-style enum, all variants covered
    let code = r#"
        enum Option {
            Some(u64),
            None
        }

        entry main() {
            let o: Option = Option::Some(10);
            match o {
                Option::Some(v) => return v,
                Option::None => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_tuple_enum() {
    // Tuple-style enum, missing None variant
    let code = r#"
        enum Option {
            Some(u64),
            None
        }

        entry main() {
            let o: Option = Option::Some(10);
            match o {
                Option::Some(v) => return v
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_duplicate_tuple_enum_variant() {
    // Duplicate tuple enum variant
    let code = r#"
        enum Option {
            Some(u64),
            None
        }

        entry main() {
            let o: Option = Option::Some(10);
            match o {
                Option::Some(v) => return v,
                Option::Some(v) => return 0,
                Option::None => return 1
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_exhaustive_bool() {
    // Both true and false covered for bool
    let code = r#"
        entry main() {
            let b: bool = true;
            match b {
                true => return 1,
                false => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_bool() {
    // Only true covered for bool, missing false
    let code = r#"
        entry main() {
            let b: bool = true;
            match b {
                true => return 1
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_bool_with_default() {
    // Bool with default case is fine
    let code = r#"
        entry main() {
            let b: bool = false;
            match b {
                true => return 1,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_primitive_no_default() {
    // Primitive (u64) match without default case: should fail
    let code = r#"
        entry main() {
            match 5 {
                0 => return 0,
                5 => return 5
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_primitive_with_default() {
    // Primitive (u64) match with default case: should work
    let code = r#"
        entry main() {
            match 5 {
                0 => return 0,
                n => return n
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(5)));
}

#[test]
#[should_panic]
fn test_match_duplicate_primitive_pattern() {
    // Duplicate constant patterns for primitive match
    let code = r#"
        entry main() {
            match 5 {
                5 => return 1,
                5 => return 2,
                _ => return 0
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_exhaustive_generic_enum() {
    // Generic enum with all variants covered
    let code = r#"
        enum Result<T, E> {
            Ok(T),
            Err(E)
        }

        entry main() {
            let r: Result<u64, string> = Result<u64, string>::Ok(100);
            match r {
                Result::Ok(val) => return val,
                Result::Err(e) => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(100)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_generic_enum() {
    // Generic enum missing Err variant
    let code = r#"
        enum Result<T, E> {
            Ok(T),
            Err(E)
        }

        entry main() {
            let r: Result<u64, string> = Result<u64, string>::Ok(100);
            match r {
                Result::Ok(val) => return val
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_match_exhaustive_mixed_enum() {
    // Mixed enum (unit, tuple, struct variants) all covered
    let code = r#"
        enum Mixed {
            Unit,
            Tuple(u64, bool),
            Struct { name: string, value: u64 }
        }

        entry main() {
            let m: Mixed = Mixed::Tuple(10, true);
            match m {
                Mixed::Unit => return 0,
                Mixed::Tuple(n, b) => return n,
                Mixed::Struct { name, value } => return value
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
#[should_panic]
fn test_match_non_exhaustive_mixed_enum() {
    // Mixed enum missing Struct variant
    let code = r#"
        enum Mixed {
            Unit,
            Tuple(u64, bool),
            Struct { name: string, value: u64 }
        }

        entry main() {
            let m: Mixed = Mixed::Tuple(10, true);
            match m {
                Mixed::Unit => return 0,
                Mixed::Tuple(n, b) => return n
            };
            return 99
        }
    "#;
    run_code(code);
}

// ===== Number matching tests =====

#[test]
fn test_match_number_exact() {
    let code = r#"
        entry main() {
            match 42 {
                0 => return 0,
                42 => return 1,
                _ => return 99
            };
            return 100
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_number_default_fallthrough() {
    let code = r#"
        entry main() {
            match 7 {
                0 => return 0,
                1 => return 1,
                n => return n
            };
            return 100
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(7)));
}

#[test]
fn test_match_number_range() {
    let code = r#"
        entry main() {
            match 3 {
                0..10 => return 1,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_number_range_no_match() {
    let code = r#"
        entry main() {
            match 50 {
                0..10 => return 1,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_match_number_multiple_ranges() {
    let code = r#"
        entry main() {
            match 25 {
                0..10 => return 1,
                10..20 => return 2,
                20..30 => return 3,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(3)));
}

#[test]
fn test_match_number_range_and_exact() {
    // Exact value takes priority when listed first
    let code = r#"
        entry main() {
            match 5 {
                5 => return 1,
                0..10 => return 2,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_number_range_boundary() {
    // Test the lower boundary of a range
    let code = r#"
        entry main() {
            match 0 {
                0..5 => return 1,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_u8() {
    let code = r#"
        entry main() {
            let v: u8 = 10;
            match v {
                0 => return 0,
                10 => return 1,
                _ => return 99
            };
            return 100
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_u128() {
    let code = r#"
        entry main() {
            let v: u128 = 999;
            match v {
                0 => return 0,
                999 => return 1,
                _ => return 99
            };
            return 100
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
#[should_panic]
fn test_match_number_no_default() {
    // Number match requires default (or is non-exhaustive)
    let code = r#"
        entry main() {
            match 5 {
                0 => return 0,
                1 => return 1
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_number_duplicate_exact() {
    let code = r#"
        entry main() {
            match 10 {
                10 => return 1,
                10 => return 2,
                _ => return 0
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_number_duplicate_range() {
    let code = r#"
        entry main() {
            match 5 {
                0..10 => return 1,
                0..10 => return 2,
                _ => return 0
            };
            return 99
        }
    "#;
    run_code(code);
}

// ===== String matching tests =====

#[test]
fn test_match_string_exact() {
    let code = r#"
        entry main() {
            let s: string = "hello";
            match s {
                "world" => return 0,
                "hello" => return 1,
                _ => return 99
            };
            return 100
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_string_default() {
    let code = r#"
        entry main() {
            let s: string = "unknown";
            match s {
                "hello" => return 1,
                "world" => return 2,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_match_string_empty() {
    let code = r#"
        entry main() {
            let s: string = "";
            match s {
                "" => return 1,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_match_string_multiple() {
    let code = r#"
        entry main() {
            let s: string = "c";
            match s {
                "a" => return 1,
                "b" => return 2,
                "c" => return 3,
                "d" => return 4,
                _ => return 0
            };
            return 99
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(3)));
}

#[test]
fn test_match_string_named_default() {
    // Named default captures the value
    let code = r#"
        entry main() {
            let s: string = "test";
            match s {
                "hello" => return 0,
                v => {
                    if v == "test" {
                        return 1
                    }
                    return 99
                }
            };
            return 100
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
#[should_panic]
fn test_match_string_no_default() {
    // String match without default: non-exhaustive
    let code = r#"
        entry main() {
            let s: string = "hello";
            match s {
                "hello" => return 1,
                "world" => return 2
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
#[should_panic]
fn test_match_string_duplicate() {
    // Duplicate string pattern
    let code = r#"
        entry main() {
            let s: string = "hello";
            match s {
                "hello" => return 1,
                "hello" => return 2,
                _ => return 0
            };
            return 99
        }
    "#;
    run_code(code);
}

#[test]
fn test_foreach_map_mapping_found() {
    let code = r#"
        entry main() {
            let artists: map<u64, string> = {1: "paul", 2: "john", 3: "triton"};
            
            foreach n in artists.keys() {
                artists.get(n);
            }

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_function_pointer() {
    let code = r#"
        fn foo() -> u64 {
            return 42
        }

        fn bar(f: fn() -> u64) -> u64 {
            return f() / 2
        }

        entry main() {
            return bar(foo)
        }
    "#;

    assert_eq!(run_code_id(code, 2), Primitive::Integer(PrimitiveInteger::U64(21)));

    let code = r#"
        struct Foo {
            value: u64
        }

        fn foo() -> Foo {
            return Foo {
                value: 10
            }
        }

        fn abc() -> fn() -> Foo {
            return foo
        }

        fn bar(f: fn() -> Foo) -> u64 {
            return f().value
        }

        entry main() {
            return bar(abc())
        }
    "#;

    assert_eq!(run_code_id(code, 3), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_function_pointer_with_local_context() {
    let code = r#"
        struct Foo {
            value: u64
        }

        fn foo(value: u64) -> Foo {
            return Foo {
                value
            }
        }

        fn abc() -> closure() -> Foo {
            let a: u64 = 10
            return || {
                return foo(a)
            }
        }

        fn bar(f: closure() -> Foo) -> u64 {
            return f().value
        }

        entry main() {
            return bar(abc())
        }
    "#;

    // It should borrow the "abc" function chunk manager
    // until the dynamic call has been executed
    // set to 4 because our closure create a function
    assert_eq!(run_code_id(code, 4), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_function_pointer_with_multiple_returns() {
    let code = r#"
        fn foo(value: u64) {
            let b: u64 = value * 2;
            assert(b == 20);
        }

        fn abc() -> closure() {
            let a: u64 = 10
            return || {
                println("closure")
                foo(a)
            }
        }

        fn abc2() -> closure() {
            return abc()
        }

        fn bar(f: closure()) {
            f()
        }

        entry main() {
            bar(abc2())
            return 0
        }
    "#;

    // It should borrow the "abc" function chunk manager
    // until the dynamic call has been executed
    // set to 4 because our closure create a function
    assert_eq!(run_code_id(code, 5), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_closure() {
    let code = r#"
        fn bar(f: closure() -> u64) -> u64 {
            return f() / 2
        }

        entry main() {
            return bar(|| {
                return 10
            })
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(5)));

    let code = r#"
        fn bar(f: closure(u64) -> u64) -> u64 {
            return f(4) / 2
        }

        fn foo(a: u64) -> u64 {
            return a * 5
        }

        entry main() {
            return bar(foo)
        }
    "#;

    assert_eq!(run_code_id(code, 2), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_closure_with_external_context() {
    let code = r#"
        fn bar(f: closure() -> u64) -> u64 {
            return f() / 2
        }

        entry main() {
            let a: u64 = 50;
            return bar(|| {
                return a * 10
            })
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(250)));
}

#[test]
fn test_function_assign() {
    let code = r#"
        fn foo() -> u64 {
            return 10
        }

        fn bar(a: u64) -> u64 {
            return a + foo()
        }

        entry main() {
            let a: u64 = 0
            a = bar(a)
            return a
        }
    "#;

    assert_eq!(run_code_id(code, 2), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_callback_from_syscall() {
    let code = r#"
        entry main() {
            let a: optional<u64> = null;
            return a.unwrap_or_else(|| {
                return 10
            })
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(10)));
}

#[test]
fn test_tuples_for_each() {
    let code = r#"
        entry main() {
            let values: (u32, u32)[] = [(0, 1), (0, 1)]

            foreach (a, b) in values {
                assert(a == 0);
                assert(b == 1);
            }

            return 0
        }
    "#;

    assert_eq!(run_code_id(code, 0), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_tuples_flatten() {
    let code = r#"
        fn foo(c: u64) -> (u64, u64) {
            let a: u64 = c;
            let b: (u64, u64) = (a, a + 10);
            debug(b);
            return b
        }

        entry main() {
            let a: u64 = 10;
            let (a, b): (u64, u64) = foo(a);

            return a + b
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(30)));
}

#[test]
fn test_access_removed_value() {
        let code = r#"
        entry main() {
            let a: u64[] = [10];
            let b: u64 = a[0];
            a.remove(0);
            a.push(50);
            a.push(70);

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_array_any() {
    let code = r#"
        entry main() {
            let v: any[] = [1, "aaa", false];
            v.push([6, 5]);

            let inner: u64[] = v[3];
            return (v[3] as u64[])[0] + inner[1];
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(11)));
}

#[test]
fn test_any_cast_array() {
    let code = r#"
        entry main() {
            let a: any = [42];

            for i: u64 = 0; i < 3; i += 1 {
                a = [a];
            }

            assert((a as u64[][][][])[0][0][0][0] == 42);
            (a as u64[][][])[0][0][0] = 50;

            return (a as u64[][][])[0][0][0];
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(50)));
}

#[test]
fn test_max_array_depth() {
    let code = r#"
        entry main() {
            let a: u64[][][][][][][][][][][][][][][][] = [[[[[[[[[[[[[[[[42]]]]]]]]]]]]]]]];
            return a[0][0][0][0][0][0][0][0][0][0][0][0][0][0][0][0];
        }
    "#;
    assert!(try_run_code(code, 0).is_err());

    // Source expression nesting is still bounded by the parser.
    let code = r#"
        entry main() {
            let a: u64[][][][][][][][][][][][][][][][][] = [[[[[[[[[[[[[[[[[42]]]]]]]]]]]]]]]]];
            return a[0][0][0][0][0][0][0][0][0][0][0][0][0][0][0][0][0];
        }
    "#;
    assert!(try_run_code(code, 0).is_err());

    // Runtime nesting may exceed the parser/constant input limits.
    let code = r#"
        entry main() {
            let a: any = [42];

            for i: u64 = 0; i < 15; i += 1 {
                a = [a];
            }

            // 16 depth, + 1 added
            (a as u64[][][][][][][][][][][][][][][][][])[0][0][0][0][0][0][0][0][0][0][0][0][0][0][0][0] = [50];

            // 17 depth
            return (a as u64[][][][][][][][][][][][][][][][][])[0][0][0][0][0][0][0][0][0][0][0][0][0][0][0][0][0];
        }
    "#;
    assert_eq!(try_run_code(code, 0).unwrap(), PrimitiveInteger::U64(50).into());
}

#[test]
fn test_max_map_depth() {
    let code = r#"
        entry main() {
            let a: map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, u64>>>>>>>>>>>>>>>> = {
                0: {
                    0: {
                        0: {
                            0: {
                                0: {
                                    0: {
                                        0: {
                                            0: {
                                                0: {
                                                    0: {
                                                        0: {
                                                            0: {
                                                                0: {
                                                                    0: {
                                                                        0: {
                                                                            0: 42
                                                                        }
                                                                    }
                                                                }
                                                            }
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            };

            return a.get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
        }
    "#;

    assert!(try_run_code(code, 0).is_err());

    let code = r#"
        entry main() {
            let a: map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, map<u64, u64>>>>>>>>>>>>>>>>> = {
                0: {
                    0: {
                        0: {
                            0: {
                                0: {
                                    0: {
                                        0: {
                                            0: {
                                                0: {
                                                    0: {
                                                        0: {
                                                            0: {
                                                                0: {
                                                                    0: {
                                                                        0: {
                                                                            0: {
                                                                                0: 42
                                                                            }
                                                                        }
                                                                    }
                                                                }
                                                            }
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            };

            return a.get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
                .get(0)
                .unwrap()
        }
    "#;

    assert!(try_run_code(code, 0).is_err());
}

#[test]
fn test_generic_types_foreach() {
    let code = r#"
        entry main() {
            let v: map<string, u64> = {
                "hello": 10,
                "world": 25,
            };

            let total: u64 = 0;
            foreach (_, v) in v.entries() {
                // local context declaration
                let tmp: u64 = 0;
                tmp += v;
                total += tmp;
            }

            return total
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(35)));
}

#[test]
fn test_pop_injection_on_jump() {
    // key.len() returns a value which has to be popped
    // it is done by our automatic dangling values handler
    // but because the if is configured as a jump, it may create
    // a shift in the actual index of the instructions
    let code = r#"
        entry main() {
            let key: string = "hello"
            key.len();

            if key == "aaaa" {
                key.len();
            }

            return 0;
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_struct_with_function() {
    let code = r#"
        struct Foo {
            value: u64
        }

        fn (self Foo) get_value() -> u64 {
            return self.value
        }

        fn (self Foo) stuff() {
            
        }

        entry main() {
            let foo: Foo = Foo { value: 42 };
            return foo.get_value()
        }
    "#;

    assert_eq!(run_code_id(code, 2), Primitive::Integer(PrimitiveInteger::U64(42)));
}

#[test]
fn test_enum_with_function() {
    let code = r#"
        enum Foo {
            A { value: u64 },
            B { value: u64 },
            C
        }

        fn (self Foo) get_value() -> u64 {
            match self {
                Foo::A { value } => return value,
                Foo::B { value } => return value * 2,
                Foo::C => return 0
            };

            return panic("unreachable")
        }

        entry main() {
            let foo: Foo = Foo::B { value: 21 };
            return foo.get_value()
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(42)));
}

#[test]
fn test_voidable_type_no_return() {
    let code = r#"
        entry main() {
            // Type is voidable, so if its not handled
            // the value is not counted by the compiler
            test();
            return 0
        }
    "#;

    let mut env = EnvironmentBuilder::default();
    env.register_native_function("test", None, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| Ok(SysCallResult::None)) }, 0, Some(Type::Voidable(Box::new(Type::U64))));

    let (module, env) = prepare_module_with(code, env);
    assert_eq!(run_internal(module, &env, 0).unwrap(), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_voidable_type() {
    let code = r#"
        entry main() {
            let v: u64 = test();
            return test() * v;
        }
    "#;

    let mut env = EnvironmentBuilder::default();
    env.register_native_function("test", None, vec![], unsafe { FunctionHandler::sync_unchecked(|_, _, _, _, _heap| Ok(SysCallResult::Return(Primitive::Integer(PrimitiveInteger::U64(100)).into()))) }, 0, Some(Type::Voidable(Box::new(Type::U64))));

    let (module, env) = prepare_module_with(code, env);
    assert_eq!(run_internal(module, &env, 0).unwrap(), Primitive::Integer(PrimitiveInteger::U64(100 * 100)));
}

#[test]
fn test_optional_value_type() {
    let code = r#"
        entry main() {
            let v: optional<u64> = 10;
            let value = v.unwrap();
            return value
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_raw_value_cast_to_optional() {
    let code = r#"
        entry main() {
            let v = 10u64 as optional<u64>;
            return v.unwrap()
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );

    let code = r#"
        fn foo() -> (string, u64) {
            return ("hello!", 10)
        }

        entry main() {
            let (_, v): (string, optional<u64>) = foo();
            return v.unwrap()
        }
    "#;

    assert_eq!(
        run_code_id(code, 1),
        Primitive::Integer(PrimitiveInteger::U64(10))
    );
}

#[test]
fn test_destructive_unwrap() {
    let code = r#"
        entry main() {
            let a: optional<u64> = 10;
            let b: u64 = a.unwrap();
            // This would fail if unwrap consumed 'a' (making it null)
            let c: u64 = a.unwrap();
            return b + c
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(20))
    );
}

#[test]
fn test_destructive_unwrap_struct() {
    let code = r#"
        struct Test { v: u64 }
        entry main() {
            let t: Test = Test { v: 10 };
            let a: optional<Test> = t;
            let b: Test = a.unwrap();
            // This would fail if unwrap consumed 'a'
            let c: Test = a.unwrap();
            return b.v + c.v
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(20))
    );
}

#[test]
fn test_destructive_expect() {
    let code = r#"
        entry main() {
            let a: optional<u64> = 10;
            let b: u64 = a.expect("error");
            // This would fail if expect consumed 'a'
            let c: u64 = a.expect("error");
            return b + c
        }
    "#;

    assert_eq!(
        run_code(code),
        Primitive::Integer(PrimitiveInteger::U64(20))
    );
}

#[test]
fn test_tuples_any() {
    let code = r#"
        fn tuples() -> any {
            return (0, 0)
        }

        entry main() {
            let (a, b) = tuples();

            // to_be_bytes will not work without a cast
            // because you have to force the type
            (a as u64).to_be_bytes();

            assert(a == 0);
            assert(b == 0);

            return 0
        }
    "#;

    assert_eq!(run_code_id(code, 1), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_generics_struct() {
    let code = r#"
        struct Foo<T> {
            value: T
        }

        entry main() {
            let a = Foo { value: 1000u64 };
            return a.value
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1000)));

    let code = r#"
        struct Foo<T> {
            value: T[]
        }

        entry main() {
            let a = Foo { value: [1000u64] };
            return a.value.len() as u64 + a.value[0]
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1001)));

    let code = r#"
        struct Inner<T> {
            data: T
        }

        struct Foo<T> {
            value: Inner<T>[]
        }

        entry main() {
            let a = Foo { value: [Inner { data: 1000u64 }] };
            return a.value.len() as u64 + a.value[0].data
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1001)));
}

#[test]
fn test_u8_max_to_bytes_len() {
    let code = r#"
        entry main() {
            return (u8::MAX*1).to_be_bytes().len() as u64
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));
}

#[test]
fn test_div_by_zero_panic() {
    let code = r#"
        entry main() {
            let a: u64 = 10;
            let b: u64 = 0;
            return a / b
        }
    "#;

    let result = try_run_code(code, 0);
    assert!(matches!(result, Err(VMError::DivisionByZero)));

    let code = r#"
        entry main() {
            let a: u64 = 10;
            let b: u64 = 0;
            return a.saturating_div(b)
        }
    "#;
    let result = try_run_code(code, 0);
    assert!(matches!(result, Err(VMError::DivisionByZero)));

    let code = r#"
        entry main() {
            let a: u64 = 10;
            let b: u64 = 0;
            return a.wrapping_div(b)
        }
    "#;
    let result = try_run_code(code, 0);
    assert!(matches!(result, Err(VMError::DivisionByZero)));

    let code = r#"
        entry main() {
            let a: u64 = 10;
            let b: u64 = 0;
            return a % b
        }
    "#;
    let result = try_run_code(code, 0);
    assert!(matches!(result, Err(VMError::DivisionByZero)));

    let code = r#"
        entry main() {
            let a: u64 = 10;
            let b: u64 = 0;
            return a.wrapping_rem(b)
        }
    "#;
    let result = try_run_code(code, 0);
    assert!(matches!(result, Err(VMError::DivisionByZero)));
}

#[test]
fn test_sort() {
    let code = r#"
        entry main() {
            let a: u64[] = [5, 3, 8, 1, 2];
            a.sort(true);
            assert(a == [1, 2, 3, 5, 8]);

            a.reverse();
            assert(a == [8, 5, 3, 2, 1]);

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_array_map() {
    let code = r#"
        entry main() {
            let a: u64[] = [1, 2, 3, 4, 5, 6];
            let b: u64[] = a.map(|x: u64| { return x * 2; });
            assert(b == [2, 4, 6, 8, 10, 12]);

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_array_map_double_depth() {
    let code = r#"
        entry main() {
            let a: u64[][] = [[1, 2], [3, 4], [5, 6]];
            let b: u64[][] = a.map(|x: u64[]| {
                return x.map(|y: u64| {
                    return y * 2;
                });
            });
            assert(b == [[2, 4], [6, 8], [10, 12]]);

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_array_map_double_depth_with_context_var() {
    let code = r#"
        entry main() {
            let a: u64[][] = [[1, 2], [3, 4], [5, 6]];
            let b: u64 = 1;
            let b: u64[][] = a.map(|x: u64[]| {
                let c: u64 = b + 1;
                return x.map(|y: u64| {
                    b *= 2;
                    return y * (c + b);
                });
            });
            println(b);
            assert(b == [[4, 12], [39, 84], [245, 486]]);

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_array_sort_by_key() {
    let code = r#"
        struct Foo {
            value: u64
        }

        entry main() {
            let a: Foo[] = [Foo { value: 5 }, Foo { value: 3 }, Foo { value: 8 }, Foo { value: 1 }, Foo { value: 2 }];
            a.sort_by_key(|x: Foo| { return x.value; }, true);

            assert(a[0].value == 1);
            assert(a[1].value == 2);
            assert(a[2].value == 3);
            assert(a[3].value == 5);
            assert(a[4].value == 8);

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_reserved_word_as_var_name() {
    let code = r#"
        struct Foo {
            entry: u64,
            bytes: u64,
            string: u64,
        }

        entry main() {
            let string = Foo {
                entry: 42,
                bytes: 15,
                string: 1
            };

            return string.string + string.bytes + string.entry;
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(58)));
}

#[test]
fn test_u64_behind_any() {
    let code = r#"
        entry main() {
            let a: any = 42u64;
            return ((a as u256) + 8u256) as u64;
        }
    "#;
    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(50)));
}

#[test]
fn test_multi_condition() {
    let code = r#"
        entry main() {
            if true {
                if true {
                } else {
                    return 1
                }
            } else {
                return 2
            }
            return 0;
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_enum_matching() {
    let code = r#"
        entry main() {
            let v: u8 = 1;
            match v {
                1 => return 1,
                _ => panic("should not match")
            };

            return 0
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(1)));

        let code = r#"
        entry main() {
            let v: u8 = 1;
            match v {
                0..1 => return 1,
                1..2 => return 0,
                _ => panic("should not match")
            };

            return 999
        }
    "#;

    assert_eq!(run_code(code), Primitive::Integer(PrimitiveInteger::U64(0)));
}

#[test]
fn test_async_callback_with_two_params() {
    use futures::FutureExt;

    struct CallbackCount(usize);

    tid!(CallbackCount);

    // Define state for async callback
    struct AsyncMapState {
        closure_ptr: StackValue,
        index: usize,
        ptr: StackValue,
        tmp: StackValue,
    }

    // Async callback function that receives element and index as parameters
    fn async_map_callback<'a, 'ty, 'r, M: 'static>(
        state: CallbackState,
        params: FnParams<'a>,
        heap: &'a mut Heap,
        context: &'a mut VMContext<'ty, 'r>,
    ) -> LocalBoxFuture<'a, Result<SysCallResult<M>, EnvironmentError>> {
        async move {
            context.get_mut::<CallbackCount>().unwrap().0 += 1;
            context.increase_gas_usage(3)?;
            let mut state = state
                .downcast::<AsyncMapState>()
                .map_err(|_| EnvironmentError::InvalidCallbackState)?;

            // First param is the mapped value from the closure
            let mapped_value = params
                .first()
                .ok_or(EnvironmentError::InvalidCallbackParameters)?
                .clone();

            let mapped = mapped_value.into_owned(heap).unwrap();
            let mapped = heap.insert(mapped);
            let tmp = state.tmp.as_mut_vec(heap)?;
            tmp.push(mapped);

            state.index += 1;

            let next = state.ptr
                .as_vec(heap)?
                .get(state.index)
                .cloned();

            if let Some(next_element) = next {
                Ok(SysCallResult::ExecuteAndCallback {
                    ptr: state.closure_ptr.clone(),
                    params: vec![
                        next_element.clone().into(),
                        Primitive::Integer(PrimitiveInteger::U32(state.index as u32)).into()
                    ],
                    state: Box::new(*state),
                    callback_params_len: 1,
                    callback: CallbackType::Async(async_map_callback),
                })
            } else {
                Ok(SysCallResult::Return(state.tmp))
            }
        }.boxed_local()
    }

    // Native function that uses async callback
    fn async_map_indexed<'metadata, 'a, 'ty, 'r, M: 'static>(
        zelf: FnInstance<'a>,
        parameters: FnParams<'a>,
        _: &'a ModuleMetadata<'metadata, M>,
        context: &'a mut VMContext<'ty, 'r>, heap: &'a mut Heap
    ) -> LocalBoxFuture<'a, FnReturnType<M>> {
        async move {
            let closure_ptr = parameters.remove(0);
            let zelf = zelf?;
            
            let len = zelf.as_vec(&*heap)?.len();
            let vec = zelf.as_vec(&*heap)?;
            let first = vec.first().cloned();
            context.increase_gas_usage(len as u64 * 10)?;

            let Some(first) = first else {
                return Ok(SysCallResult::Return(RuntimeValue::Object(Vec::new()).into()))
            };

            Ok(SysCallResult::ExecuteAndCallback {
                ptr: closure_ptr.clone(),
                params: vec![
                    first.clone().into(),
                    Primitive::Integer(PrimitiveInteger::U32(0)).into()
                ],
                state: Box::new(AsyncMapState {
                    closure_ptr,
                    index: 0,
                    ptr: zelf.take(),
                    tmp: RuntimeValue::Object(Vec::new()).into(),
                }),
                callback_params_len: 1,
                callback: CallbackType::Async(async_map_callback),
            })
        }.boxed_local()
    }

    let code = r#"
        entry main() {
            let arr: u64[] = [10, 20, 30];
            let result: u64[] = arr.async_map_indexed(|element: u64, index: u32| {
                assert(index < 3);
                return element + index as u64
            });
            assert(result.len() == 3);
            assert(result[0] == 10);
            assert(result[1] == 21);
            assert(result[2] == 32);

            return result[0] + result[1] + result[2]
        }
    "#;

    let mut env = EnvironmentBuilder::<()>::default();
    env.register_native_function(
        "async_map_indexed",
        Some(Type::Array(Box::new(Type::T(Some(0))))),
        vec![
            ("mapper", Type::Closure(ClosureType::new(
                // Takes a tuple of (element, index)
                vec![Type::T(Some(0)), Type::U32],
                Some(Type::T(Some(0)))
            )))
        ],
        unsafe { FunctionHandler::async_unchecked(async_map_indexed) },
        10,
        Some(Type::Array(Box::new(Type::T(Some(0))))),
    );

    let (module, environment) = prepare_module_with(code, env);
    
    // Async callbacks borrow the execution's context for their whole future.
    let mut vm = VM::default();
    vm.context_mut().insert(CallbackCount(0));
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    vm.invoke_chunk_id_unchecked(0).expect("valid entry chunk");
    
    let result = vm.run_blocking().expect("run failed");
    let result = result.as_u64().expect("u64 result");
    // Expected: [10+0, 20+1, 30+2] = [10, 21, 32] => sum = 63
    assert_eq!(result, 63);
    assert_eq!(vm.context().get::<CallbackCount>().unwrap().0, 3);
}

// Helper to prepare module with enforce_public_parameters enabled
#[track_caller]
fn prepare_module_with_enforced_params(code: &str) -> (Module, Environment<()>) {
    let env = EnvironmentBuilder::default();
    let tokens: Vec<_> = Lexer::new(code).into_iter().collect::<Result<_, _>>().unwrap();
    let (program, _) = Parser::with(tokens.into_iter(), &env).parse().unwrap();

    let env = env.build();
    let module = Compiler::new(&program, &env)
        .with_enforce_public_parameters(true)
        .compile()
        .unwrap();

    (module, env)
}

#[test]
fn test_entry_params_order_single_param() {
    let code = r#"
        entry main(a: u64) {
            return a;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Call with correct type
    vm.invoke_chunk_with_args(0, [Primitive::Integer(PrimitiveInteger::U64(42))].into_iter()).expect("valid call");
    let result = vm.run_blocking().expect("run failed");
    assert_eq!(result.as_u64().unwrap(), 42);
}

#[test]
fn test_entry_params_order_multiple_params() {
    let code = r#"
        entry main(a: u64, b: u32, c: bool) {
            if c {
                return a + (b as u64);
            }
            return 0;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Call with correct types in correct order
    vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(100)),
        Primitive::Integer(PrimitiveInteger::U32(50)),
        Primitive::Boolean(true),
    ].into_iter()).expect("valid call");
    
    let result = vm.run_blocking().expect("run failed");
    assert_eq!(result.as_u64().unwrap(), 150);
}

#[test]
fn test_entry_params_wrong_type_first() {
    let code = r#"
        entry main(a: u64, b: u32) {
            return a + (b as u64);
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // First param is wrong type (u32 instead of u64)
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U32(100)), // Wrong! Should be u64
        Primitive::Integer(PrimitiveInteger::U32(50)),
    ].into_iter());
    
    assert!(matches!(result, Err(VMError::InvalidEntryParameterType(0))));
}

#[test]
fn test_entry_params_wrong_type_second() {
    let code = r#"
        entry main(a: u64, b: u32) {
            return a + (b as u64);
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Second param is wrong type (u64 instead of u32)
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(100)),
        Primitive::Integer(PrimitiveInteger::U64(50)), // Wrong! Should be u32
    ].into_iter());
    
    assert!(matches!(result, Err(VMError::InvalidEntryParameterType(1))));
}

#[test]
fn test_entry_params_wrong_count() {
    let code = r#"
        entry main(a: u64, b: u32) {
            return a + (b as u64);
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Too few params
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(100)),
    ].into_iter());
    
    assert!(matches!(result, Err(VMError::InvalidEntryParametersCount { expected: 2, found: 1 })));
}

#[test]
fn test_entry_params_wrong_count_too_many() {
    let code = r#"
        entry main(a: u64) {
            return a;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Too many params
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(100)),
        Primitive::Integer(PrimitiveInteger::U64(50)),
    ].into_iter());
    
    assert!(matches!(result, Err(VMError::InvalidEntryParametersCount { expected: 1, found: 2 })));
}

#[test]
fn test_entry_params_string() {
    let code = r#"
        entry main(name: string) {
            return name.len() as u64;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Call with correct string type
    vm.invoke_chunk_with_args(0, [
        Primitive::String("hello".to_string()),
    ].into_iter()).expect("valid call");
    
    let result = vm.run_blocking().expect("run failed");
    assert_eq!(result.as_u64().unwrap(), 5);
}

#[test]
fn test_entry_params_string_wrong_type() {
    let code = r#"
        entry main(name: string) {
            return name.len() as u64;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Call with wrong type (u64 instead of string)
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(42)),
    ].into_iter());
    
    assert!(matches!(result, Err(VMError::InvalidEntryParameterType(0))));
}

#[test]
fn test_entry_params_bool() {
    let code = r#"
        entry main(flag: bool) {
            if flag {
                return 1;
            }
            return 0;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    vm.invoke_chunk_with_args(0, [
        Primitive::Boolean(true),
    ].into_iter()).expect("valid call");
    
    let result = vm.run_blocking().expect("run failed");
    assert_eq!(result.as_u64().unwrap(), 1);
}

#[test]
fn test_entry_params_bool_wrong_type() {
    let code = r#"
        entry main(flag: bool) {
            if flag {
                return 1;
            }
            return 0;
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Call with wrong type (u64 instead of bool)
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(1)),
    ].into_iter());
    
    assert!(matches!(result, Err(VMError::InvalidEntryParameterType(0))));
}

#[test]
fn test_entry_params_optional() {
    let code = r#"
        entry main(value: optional<u64>) {
            return value.unwrap_or(999);
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    // Test with Some value
    {
        let mut vm = VM::default();
        vm.append_module(ModuleMetadata {
            module: (&module).into(),
            environment: (&environment).into(),
            metadata: (&()).into(),
        }).expect("module");
        vm.context_mut().set_gas_limit(10u64.pow(8u32));
        
        vm.invoke_chunk_with_args(0, [
            Primitive::Integer(PrimitiveInteger::U64(42)),
        ].into_iter()).expect("valid call");
        
        let result = vm.run_blocking().expect("run failed");
        assert_eq!(result.as_u64().unwrap(), 42);
    }
    
    // Test with None (null)
    {
        let mut vm = VM::default();
        vm.append_module(ModuleMetadata {
            module: (&module).into(),
            environment: (&environment).into(),
            metadata: (&()).into(),
        }).expect("module");
        vm.context_mut().set_gas_limit(10u64.pow(8u32));
        
        vm.invoke_chunk_with_args(0, [
            Primitive::Null,
        ].into_iter()).expect("valid call");
        
        let result = vm.run_blocking().expect("run failed");
        assert_eq!(result.as_u64().unwrap(), 999);
    }
}

#[test]
fn test_entry_params_all_number_types() {
    let code = r#"
        entry main(a: u8, b: u16, c: u32, d: u64, e: u128) {
            return (a as u64) + (b as u64) + (c as u64) + d + (e as u64);
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U8(1)),
        Primitive::Integer(PrimitiveInteger::U16(2)),
        Primitive::Integer(PrimitiveInteger::U32(3)),
        Primitive::Integer(PrimitiveInteger::U64(4)),
        Primitive::Integer(PrimitiveInteger::U128(5)),
    ].into_iter()).expect("valid call");
    
    let result = vm.run_blocking().expect("run failed");
    assert_eq!(result.as_u64().unwrap(), 15);
}

#[test]
fn test_entry_params_mixed_wrong_order() {
    let code = r#"
        entry main(a: u8, b: u16, c: u32) {
            return (a as u64) + (b as u64) + (c as u64);
        }
    "#;

    let (module, environment) = prepare_module_with_enforced_params(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Pass params in wrong order (u32, u16, u8 instead of u8, u16, u32)
    let result = vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U32(1)), // Wrong! Should be u8
        Primitive::Integer(PrimitiveInteger::U16(2)),
        Primitive::Integer(PrimitiveInteger::U8(3)),  // Wrong! Should be u32
    ].into_iter());
    
    // Should fail on first parameter (index 0)
    assert!(matches!(result, Err(VMError::InvalidEntryParameterType(0))));
}

#[test]
fn test_entry_without_enforced_params_accepts_any() {
    // Without with_enforce_public_parameters, no type checking happens
    let code = r#"
        entry main(a: u64, b: u32) {
            return a + (b as u64);
        }
    "#;

    // Use standard prepare_module (no enforce_public_parameters)
    let (module, environment) = prepare_module(code);
    
    let mut vm = VM::default();
    vm.append_module(ModuleMetadata {
        module: (&module).into(),
        environment: (&environment).into(),
        metadata: (&()).into(),
    }).expect("module");
    vm.context_mut().set_gas_limit(10u64.pow(8u32));
    
    // Even with "wrong" types, it should still accept the call
    // (though it may fail at runtime if types don't match the operations)
    // The point is invoke_public_chunk_with_args doesn't reject it
    vm.invoke_chunk_with_args(0, [
        Primitive::Integer(PrimitiveInteger::U64(100)),
        Primitive::Integer(PrimitiveInteger::U32(50)),
    ].into_iter()).expect("call should be accepted without param enforcement");
    
    let result = vm.run_blocking().expect("run failed");
    assert_eq!(result.as_u64().unwrap(), 150);
}

#[test]
fn owned_constants_preserve_nested_structs_and_enum_tags() {
    test_code_expect_return(r#"
        struct Record { value: u64 }
        enum Choice { Empty, Value(u64) }
        const RECORDS: Record[] = [Record { value: 7 }, Record { value: 11 }];
        const CHOICE: Choice = Choice::Value(13);
        entry main() {
            let result: u64 = RECORDS[1].value;
            match CHOICE {
                Choice::Empty => return 0,
                Choice::Value(value) => return result + value,
            }
            return 0;
        }
    "#, Primitive::Integer(PrimitiveInteger::U64(24)));
}

#[test]
fn constant_functions_preserve_struct_argument_and_return_types() {
    let mut builder = EnvironmentBuilder::<()>::default();
    let record = builder.register_structure("Record", [("value", Type::U64)]);
    builder.register_structure("Other", [("value", Type::U64)]);
    builder.register_const_function_with_return_type(
        "copy_record",
        Type::U64,
        vec![("record", Type::Struct(record.clone()))],
        Type::Struct(record),
        |mut values| Ok(values.remove(0)),
    );
    let invalid = "entry main() { return u64::copy_record(Other { value: 7 }).value }";
    assert!(try_parse_code_with(invalid, &builder).is_err());
    let (module, environment) = prepare_module_with(
        "entry main() { return u64::copy_record(Record { value: 7 }).value }",
        builder,
    );
    assert_eq!(
        run_internal(module, &environment, 0).unwrap(),
        Primitive::Integer(PrimitiveInteger::U64(7)),
    );
}
