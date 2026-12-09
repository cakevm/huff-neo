//! Definitions that no code reaches leave the bytecode unchanged: adding them to a contract must
//! produce the same deployment bytecode as the contract without them.

mod common;

/// The code that is used, in both CONSTRUCTOR and MAIN: a constant, a function called through an
/// inline macro, a function only called by another function, and a code table.
const USED: &str = r#"
    #define constant OWNER_SLOT = 0x00

    #define table USED_TABLE {
        0xaabbcc
    }

    #define fn INNER() = takes (1) returns (1) {
        0x02 add
    }

    #define fn OUTER() = takes (1) returns (1) {
        INNER() 0x01 add
    }

    #define fn CTOR_ONLY() = takes (1) returns (1) {
        0x03 mul
    }

    #define macro CALL_OUTER() = takes (1) returns (1) {
        OUTER()
    }

    #define macro CONSTRUCTOR() = takes (0) returns (0) {
        0x05 CTOR_ONLY() [OWNER_SLOT] sstore
    }

    #define macro MAIN() = takes (0) returns (0) {
        0x05 CALL_OUTER()
        __tablesize(USED_TABLE) __tablestart(USED_TABLE) 0x20 codecopy
        0x00 mstore 0x40 0x00 return
    }
"#;

/// Definitions nothing in `USED` reaches, of every kind that can produce code
const UNUSED: &str = r#"
    #define constant UNUSED_CONSTANT = 0x1234
    #define constant UNUSED_POINTER = FREE_STORAGE_POINTER()

    #define function unusedFunction(uint256) view returns (uint256)
    #define event UnusedEvent(uint256)
    #define error UnusedError(uint256)

    #define table UNUSED_TABLE {
        0xdeadbeef
    }

    #define jumptable UNUSED_JUMPTABLE {
        unused_label
    }

    #define jumptable__packed UNUSED_PACKED_JUMPTABLE {
        unused_label
    }

    #define fn UNUSED_FN() = takes (0) returns (0) {
        0xff pop
    }

    #define fn UNUSED_CALLER() = takes (0) returns (0) {
        UNUSED_FN() INNER()
    }

    #define macro UNUSED_MACRO() = takes (0) returns (0) {
        [UNUSED_CONSTANT] UNUSED_FN() __tablestart(UNUSED_TABLE) pop
        unused_label:
    }

    #define test UNUSED_TEST() = {
        UNUSED_MACRO() INNER() OUTER()
    }
"#;

/// Invariant: definitions no code reaches add nothing to the bytecode. Unused constants, tables,
/// macros, functions and tests leave the deployment exactly as it is without them.
#[test]
fn test_unused_definitions_leave_bytecode_unchanged() {
    let with_unused = format!("{USED}{UNUSED}");

    assert_eq!(common::compile_to_deployment(&with_unused), common::compile_to_deployment(USED));
}

/// Invariant: a function is emitted only after the top-level macro that calls it. A function only
/// the CONSTRUCTOR calls stays out of the runtime, and functions only MAIN calls stay out of the
/// constructor.
#[test]
fn test_functions_are_emitted_only_in_the_section_that_calls_them() {
    assert_eq!(
        common::compile_to_deployment(USED),
        format!(
            "{}{}{}{}{}{}{}",
            // CONSTRUCTOR, calling CTOR_ONLY at 0x0d
            "600561000a9061000d565b5f55",
            // CTOR_ONLY
            "5b6003029056",
            // Bootstrap returning the 0x31 byte runtime at 0x1c
            "603180601c3d393df3",
            // MAIN, calling OUTER at 0x1f and copying USED_TABLE from 0x2e
            "600561000a9061001f565b600361002e6020395f5260405ff3",
            // INNER at 0x19
            "5b6002019056",
            // OUTER at 0x1f, calling INNER
            "5b61002890610019565b6001019056",
            // USED_TABLE
            "aabbcc"
        )
    );
}
