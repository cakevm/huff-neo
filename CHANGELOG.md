<!-- Keep a Changelog guide -> https://keepachangelog.com -->

# Huff Neo Compiler changelog

## [1.7.3] - 2026-12-09
- Fix the Windows ARM64 build, which LLVM failed on for the evm2 interpreter loop.

## [1.7.2] - 2026-12-09
- Open `hnc test --debug` in Foundry's SolDB debugger, which replaces its previous terminal debugger.
- Fix a test that ends without `stop` or `return` running into the tables placed after it.
- Fix macro parameters named like an opcode or a keyword, such as `<pc>` or `<true>`, failing with "Invalid Argument Call Identifier".
- Fix `compile` in the JS bindings failing inside the conversion of invalid input. It now throws an error.
- Fix functions (`#define fn`) being compiled into bytecode that never calls them.

## [1.7.1] - 2026-10-24
- Add the `skip` test decorator, with an optional reason, to skip a test without compiling or running it.
  - Example: `#[skip("needs a mainnet fork")]`
- Add a remapping for each library in `lib/` without one, as forge infers them, so `#include "foundry-huff-neo/test.huff"` works after `forge install`.
  - An include such as `utils/Math.huff` now resolves into `lib/utils/` when that library exists.
- **Breaking**: Stop a test at a failed `vm.assert*`, as `forge test` does, instead of letting it run on.
  - A failed cheatcode reverts, which fails a test that passes the revert on, even with `expect_revert` or after `vm.revertToState`.
  - A test that ignores the success flag of a failed `vm.assert*` call now passes.
- **Breaking**: Reject a test with the name of a macro, which replaced the macro and made invoking it fail with "Test Invocation".
- Fix test failures showing cheatcode errors and `Error(string)` reverts as raw hex without their message.
- Fix a test that calls `vm.skip(true)` failing instead of being skipped, as in `forge test`.
- Fix a relative `#include` inside a file included by an absolute path resolving against the working directory.
- Fix a remapping applying to every occurrence of its prefix in a path, and pick the longest matching prefix as forge does.
- Update the book: document skipping tests, failed cheatcodes, and foundry-huff-neo's cheatcode macros with how `lib/` libraries are found.

## [1.7.0] - 2026-10-24
- Add the `deal(address, wei)`, `etch(address, bytes...)` and `nonce(address, n)` test decorators to set balances, code and nonces before a test runs.
  - Example: `#[deal(caller, 1000), etch(0x1000, "0x5f5ff3"), nonce(this, 5)]`
- Add the `expect_storage` and `expect_balance` test expectations to check state after a test, with an exact value or inclusive `min =` and `max =` bounds.
  - Example: `#[expect_storage([COUNTER_SLOT], 0x02), expect_balance(this, 5), expect_balance(caller, min = 1)]`
- Add Huff function calls to the traces of `hnc test --decode-internal`, named after the file that defines them and with their stack arguments and return values.
  - Example: `hnc ./src/Math.huff test -vvvv --decode-internal`
- Add the `__argsstart()` builtin, which pushes the offset of the constructor arguments so a constructor can copy and decode them as Solidity does.
  - Example: `__argsstart() dup1 codesize sub swap1 0x00 codecopy`
- Add tuple types to function, event and error definitions, such as `#define function fill((address maker, uint256 amount) order)`, with nested tuples and arrays of tuples.
  - `-g` declares each tuple type as a struct in the interface.
- Run tests on Foundry's EVM executor, the engine of `forge test`, so tests can call Foundry cheatcodes.
  - A failed `vm.assert*` cheatcode fails the test.
- **Breaking**: Use the verbosity levels of `forge test` in `hnc test`.
  - `-vv` prints console logs, `-vvv` the traces of failing tests, `-vvvv` the traces of all tests, and `-vvvvv` adds storage changes.
  - Traces are no longer printed by default, and `-vvvv` no longer prints every executed opcode.
- **Breaking**: Remove the `--gas-report` flag of `hnc test`, which never printed a report.
- **Breaking**: Take the EVM options of `forge test` in `hnc test`.
  - The fork URL moves from `-f` to `-r`.
  - Add `--ffi`, `--no-isolate`, `--initial-balance`, `--hardfork` and `--live-logs`.
  - Example: `hnc ./src/Swap.huff test -r $MAINNET_RPC --fork-block-number 21758848 --initial-balance 1000000`
- **Breaking**: Run tests with the defaults of `forge test`.
  - Tests are deployed at Foundry's test address `0x7FA9385bE102ac3EAc297483Dd6233D62b3e1496`, which changes the addresses of contracts a test creates.
  - A deployed test and its sender start with Foundry's initial balance instead of no balance and the maximum balance.
  - The calls a test makes are isolated, which raises their gas unless `--no-isolate` is passed.
- **Breaking**: Remove the `-p` flag, which printed nothing.
- **Breaking**: Reject unknown values of `-e` and of the `hnc test` `--format`, which fell back to a default.
- **Breaking**: Append the `-i` and `-n` constructor arguments as Solidity's `abi.encode` does, using the types of `#define function constructor(...)` when declared.
  - A wrong number of arguments or a value that does not fit its declared type is an error.
- **Breaking**: Remove the `__CODECOPY_DYN_ARG` builtin in favour of `__argsstart()`.
  - It copied zeros instead of the argument and needed a layout only `hnc -i` produced.
- **Breaking**: Keep the case of artifact paths, so `./src/Token.huff` is written to `artifacts/src/Token.huff.json` instead of `artifacts/SRC/TOKEN.HUFF.json`.
- Fix `-a` deleting the whole output directory before writing the artifacts, which removed the sources with `-d ./src`.
- Fix `FREE_STORAGE_POINTER()` constants used only by tests failing with "Storage Pointers Not Derived".
- Fix `-s` being ignored, so `hnc -s ./src` compiles the contracts in that directory.
- Fix `-n` without `-b` prompting for nothing and writing no artifacts.
- Fix a negative `-i` value such as `-5` being rejected as an unknown flag.
- Fix `-g` failing to write the interface for a bare file name and writing `memory` on error parameters, which solc rejects.
- Fix the gas of a test transaction being capped at 16,777,216 regardless of `--gas-limit`.
- Fix `--no-storage-caching` and `--no-rpc-rate-limit` having no effect in `hnc test`.
- Fix a test that calls a `fn` halting with `StackUnderflow` when it ends without `stop`.
- Fix the test runner panicking on invalid hex in code or calldata instead of returning an error.
- Fix `__codesize(CONSTRUCTOR)` leaving out builtins, labels and jumps, and `__codesize` being off by a byte when two macros, such as MAIN and the constructor, push each other's size.
- Fix `extcodehash` returning zero for accounts created by `hnc test`.
- Fix `remappings.txt` with Windows line endings.
- Fix the constructor in the artifact ABI and `-g`, which listed `#define function constructor` as a function and typed the `CONSTRUCTOR` macro parameters by their names.
- Fix a cached artifact being reused after the constructor arguments change, such as when `-i` is dropped.
- Update the book: show how to test a macro that jumps to a label defined in `MAIN`.
- Update the book: reorganize the test page by topic and replace its example with a tested contract.
- Update the book: document every CLI flag as implemented.
- Update the book: fix builtin names written in the wrong case.

## [1.6.2] - 2026-10-17
- Add stacked decorator blocks on tests, merged in source order, with an optional trailing comma.
  - Example: `#[calldata("0x01")] #[value(0x01),]` is the same as `#[calldata("0x01"), value(0x01)]`
- Add the `store(slot, value, at = address)` test decorator to set storage slots before a test runs.
  - Example: `#[store([OWNER_SLOT], 0xbeef), store(0x01, 0x02, at = 0x1000)]`
- Add constants, builtins, decimals, booleans, `this` and `caller` as decorator values, and build `calldata(..)` from several arguments.
  - Example: `#[calldata(__FUNC_SIG(transfer), caller, 100), value([AMOUNT])]`
- Add test decorators for the transaction and block of a test: `caller`, `gas_limit`, `gas_price`, `block_number`, `timestamp`, `basefee`, `blob_basefee`, `coinbase`, `chain_id`, `prevrandao` and `slot_number`.
  - Example: `#[caller(0xbeef), timestamp(1700000000), block_number(100)]`
- Add test expectations: `expect_revert`, `expect_partial_revert`, `expect_halt`, `expect_return` and `expect_gas`.
  - Example: `#[expect_revert(__ERROR(InsufficientBalance), 100), expect_gas(max = 30000)]`
- Add `passed`, `outcome` and `failures` to the results of `hnc test --format json`, and list every unmet expectation of a failing test.
- **Breaking**: Reject decorators above a `#define macro` or `#define fn`, which were silently ignored.
- **Breaking**: Reject a repeated `calldata` or `value` flag, where the last one used to win.
- Move the check of decorator flags and their arguments from every build to `hnc test`, and report the source location.
- Fix `value(..)` with a hex literal longer than 32 bytes panicking.
- Fix `calldata(..)` with a string that is not hex panicking.
- Fix tests that call Foundry cheatcodes silently passing. They now fail, because `hnc test` does not support cheatcodes yet.

## [1.6.1] - 2026-10-13
- Add macro arguments, loop variables, and expressions as `__ASSERT_PC` positions.
  - Example: `__ASSERT_PC(<pc>)`, `__ASSERT_PC([BASE] + <i> * 3)`
- Fix `hnc test` exiting with status 0 when a test fails, so CI or scripts can detect failing tests.
- Fix `-c` silently accepting constants that appear nowhere in the source, so a typo in a constant name fails the build.
- Fix cached artifacts being reused after the `-c` constant overrides changed, so a build always uses the current constant values.
- Fix `__codesize(RUNTIME)` in `hnc -l` and `hnc test`.
  - `hnc -l` panicked instead of printing the labels.
  - `hnc test` failed for every test that used it.
- Fix a decorated test directly after a constant, function, event, or error definition failing with `Invalid Character: "#"`.
- Update the book: document `__EMBED_TABLE` and correct the loop iteration limit to 100,000.

## [1.6.0] - 2026-10-10
- Add Glamsterdam support with `-e amsterdam` (Osaka stays the default).
  - Add opcodes `slotnum` (EIP-7843) and `dupn <n>`, `swapn <n>`, `exchange <n> <m>` (EIP-8024).
  - Raise the contract size limits to 64 KiB runtime / 128 KiB initcode (EIP-7954).
  - Use PUSH3 for jump targets beyond 64 KiB, so constructors larger than 64 KiB compile.
  - Run `hnc test` on the hardfork selected with `-e`, with gas based on its transaction cost (EIP-2780).
- **Breaking**: Enforce the initcode size limit (EIP-3860, 49,152 bytes before Amsterdam) by default.
  - Use `--no-size-limit` flag to bypass this check.
- Add constants, macro arguments, loop variables, and expressions as opcode operands.
  - Example: `dupn [DEPTH]`, `swapn <depth>`, `push2 [SIZE]`, `dupn (<i> + 17)`
- Add support for loop variables in nested loop bounds, `if` conditions, and macro arguments.
- Add support for decimal literals in macro arguments and constants.
  - Example: `MACRO(18)`, `#define constant C = 5`
- Fix `__codesize(<macro>)` used inside `<macro>`.
  - Jumps after it could land one byte early.
  - When `<macro>` was invoked from another macro, it pushed the outer macro's size.
- Fix `--relax-jumps` with `__tablestart` after a jump and with jumps inside invoked macros.
- Fix `hnc test --fork-url` forking only for the first test; later tests ran on an empty chain.

## [1.5.18] - 2026-10-07
- Fix macro arguments after `__codesize(<macro>)` not being resolved (fixes #173).
- Add `hnc -l --format json` for machine-readable label indices.
- Update to foundry v1.8.5 (requires Rust 1.98).
- Update README and book that huff2 is discontinued.
- Update dependencies.

## [1.5.17] - 2026-07-27
- Fix corrupted bytecode when a constant with an odd number of hex digits (e.g. `0x140`) is passed
  as a macro argument. The PUSH data is now byte-aligned, matching the direct `[CONST]` path.
- Update dependencies.

## [1.5.16] - 2026-05-31
- Add `__codesize(RUNTIME)`: resolves at compile time to the byte length of the runtime section
  (MAIN body + appended runtime tables). Usable in both MAIN and CONSTRUCTOR (directly or via a
  derived `#define constant`). The self-referential MAIN-side case converges via iterative MAIN
  codegen, bounded by EIP-170 (at most PUSH2). Enables Solidity-style immutables that the
  runtime reads at compile-time literal offsets, with no runtime `codesize` arithmetic. Not
  allowed inside code tables (would create a circular sizing dependency). `RUNTIME` is reserved
  as a macro name.
- `hnc --bin-runtime` (`-r`) now errors when the contract's `CONSTRUCTOR` returns its own bytecode,
  instead of silently emitting `MAIN`, which would not match the deployed runtime. Constructors
  that only initialize state (no `RETURN`) are unaffected.
- Update dependencies.

## [1.5.15] - 2026-05-24
- Update to foundry v1.7.1.
- Cap test-runner `tx.gas_limit` to EIP-7825 (`MAX_TX_GAS_LIMIT_OSAKA`, ~16M) to avoid revm simulation failure.
- Fix `__tablestart` in `CONSTRUCTOR` corrupting the auto-generated bootstrap. Tables were placed
  between the constructor body and the bootstrap, so execution fell into table bytes before the
  bootstrap ran. Constructor-only tables now sit past `main` in the deployment tail; tables shared
  between `CONSTRUCTOR` and `MAIN` are emitted once (in the runtime) and the constructor's
  `__tablestart` resolves into that copy.

  ```text
  before: [ctor_body][ctor_tables][bootstrap][main_body][main_tables][args]
                                  ↑ unreachable

  after:  [ctor_body][bootstrap][main_body][main_tables][ctor_only_tables][args]
                                ========================
                                deployed runtime code
  ```

  Note: `--relax-jumps` only shrinks JUMP/JUMPI placeholders; `__tablestart` stays `PUSH2`.

## [1.5.14] - 2026-02-03
- **Breaking**: Enforce EIP-170 contract size limit (24,576 bytes) by default.
  - Compilation now fails if the runtime bytecode exceeds the EIP-170 limit.
  - Use `--no-size-limit` flag to bypass this check.
- Increase maximum loop iterations from 10,000 to 100,000.
- Update to foundry v1.6.0-rc1.

## [1.5.13] - 2026-01-18
- Add support for `true` and `false` keywords as constant override values via `-c` CLI flag.
  - Example: `hnc test.huff -c DEBUG=true`
  - `true` is equivalent to `0x01`, `false` is equivalent to `0x00`.

## [1.5.12] - 2026-01-03
- Fix lexer not handling UTF-8 characters correctly in comments.
  - Multi-byte UTF-8 characters (e.g., `→`) in comments caused incorrect span positions for subsequent tokens.
  - The lexer now properly tracks byte positions instead of character indices.

## [1.5.11] - 2025-12-24
- Fix broken npm release workflow.

## [1.5.10] - 2025-12-24
- Fix broken npm release workflow.

## [1.5.9] - 2025-12-24
- Add support to pass builtin functions to `__VERBATIM`.
  - `__VERBATIM` can now wrap builtins that generate PUSH + value, stripping the PUSH opcode.
  - Supported: `__FUNC_SIG`, `__EVENT_HASH`, `__BYTES`, `__ERROR`, `__RIGHTPAD`, `__LEFTPAD`.
  - Example: `__VERBATIM(__FUNC_SIG("withdraw(uint256)"))` emits raw 4-byte selector without PUSH4.
- EVM version `Osaka` is now the default.
- Update to foundry v1.5.1.

## [1.5.8] - 2025-11-29
- Fix `__RIGHTPAD()` incorrectly padding odd-length hex values.
  - Example: `__RIGHTPAD(0x1af)` now produces `0x1af000...` instead of `0x01af00...`.
- Reject `0x` as valid hex value. Before it was treated as `0x00` (fixes #154).
- Update to foundry v1.5.0.

## [1.5.7] - 2025-11-09
- Fix jump placeholders not resolved when `--relax-jumps` enabled but no optimization occurs.
  - Jump placeholders (`xxxx`) remained unresolved in the bytecode.

## [1.5.6] - 2025-11-09
- Fix constants defined with builtin functions not working in code tables (fixes #149).
  - Example: `#define constant C = __RIGHTPAD(0x)` can now be used in tables with `[C]`.
- Add support for string literal constants with `__BYTES` builtin function.
  - String constants can be defined: `#define constant GREETING = "hello"`.
  - String constants must be used with `__BYTES`: `__BYTES([GREETING])` converts to UTF-8 bytes.
  - Example: `#define constant MSG = "hello"` then `__BYTES([MSG])` produces `0x68656c6c6f`.
- Add support for constant references in `__VERBATIM` builtin function.
  - `__VERBATIM` can now accept constant references: `__VERBATIM([MY_CONSTANT])`.
  - Example: `#define constant SIG = __FUNC_SIG("transfer(address,uint256)")` then `__VERBATIM([SIG])`.

## [1.5.5] - 2025-11-08
- Fix `--relax-jumps` not updating label positions always correct during iterative optimization.
  - Fix jump table entries are now correctly updated after each relaxation iteration.
  - Fixes issue where jumps at the PUSH1/PUSH2 boundary (byte 255/256) were not optimized.
  - Use correct PC for `__ASSERT_PC` after jump relaxation.
- Correctly handle decimal literals in for loop bounds (have been interpreted as hex before).
  - Example: `for(i in 0..255)` and `for(i in 0..0xff)` are now equivalent.
- Add `__EMBED_TABLE(TABLE_NAME)` builtin function to embed code tables inline.
  - Embeds table bytes at the current position instead of at the end of bytecode.
  - Each table can only be embedded once to avoid ambiguity.
  - `__tablestart(TABLE)` returns the inline embedding position for embedded tables.
- Add support for `keccak256` opcode as an alias for `sha3` (fixes #145).
    - Both `keccak256` and `sha3` compile to the same EVM opcode (0x20).
- Fix built-in functions not working inside if-statement bodies (fixes #144).
    - Example: `if (true) { __RIGHTPAD(0x1234) }`

## [1.5.4] - 2025-11-07
- Add support for `true` and `false` boolean literals in if conditions and macro arguments.
  - `true` evaluates to `0x01`, `false` evaluates to `0x00`.
  - Example: `if (true) { 0xAA } else { 0xBB }`
- Fix macro argument scoping bug where parameters leaked across macro boundaries (fixes #139).
  - Macros can no longer access parameters from parent scopes unless explicitly passed.
  - Example: If `M1(arg)` calls `M2()` without passing `arg`, then `M2` cannot use `<arg>`.
- Fix nested macro invocation resulted in stack overflow (fixes #140).
  - Example: `M1(M1(M1(<a>)))`

## [1.5.3] - 2025-11-06
- Introducing `--relax-jumps` CLI flag to optimize jump instructions from PUSH2 to PUSH1.
  - Optimizes jump instructions from PUSH2 to PUSH1 when jump targets are 0-255.
  - Reduces deployment gas costs, but will not affect runtime gas costs.
- Removed unimplemented `--optimize` flag.
- Fix parser bug where `for` loops and `if/else` statements after labels were rejected.
- Allow `for`, `if`, and `else` to be used as label names.
- Add parser support for `<arg>` in if/for expressions (fixes #129).
  - Example: `if (<MODE> == 0x01) { ... }`
- Add support for builtin functions as macro arguments (fixes #130).
  - Builtin functions can now be passed as macro arguments: `__FUNC_SIG`, `__EVENT_HASH`, `__BYTES`, `__RIGHTPAD`.
  - Example: `MACRO(__FUNC_SIG(transfer))`
- Reject macros names that are equal to reserved builtin function names (fixes #131).
- Fix stack overflow and argument resolution errors in nested macro invocations with labels (fixes #133).
  - Example: `M2(M3(<arg>))` followed by a label now compiles without errors.
- Add Windows ARM64 (`aarch64-pc-windows-msvc`) binary to release targets.

## [1.5.2] - 2025-11-05
- Add compile-time if/else if/else statements.
  - Example: `if ([MODE] == 0x01) { 0xAA } else if ([MODE] == 0x02) { 0xBB } else { 0xCC }`
- Fix constant substitution failing when referencing builtin functions (fixes #122).
  - Example: `#define constant C1 = __RIGHTPAD(0x)` and `#define constant C2 = [C1]` now works correctly.
  - Applies to all builtin functions: `__FUNC_SIG`, `__EVENT_HASH`, `__RIGHTPAD`, `__LEFTPAD`, `__BYTES`.
- Fix nested macro invocation argument scoping issue (fixes #123).
  - The compiler now properly searches through the entire invocation stack to resolve argument names.

## [1.5.1] - 2025-11-04
- Throw error for circular constant dependencies to prevent infinite loops during constant evaluation.
  - Detects direct cycles (A = B, B = A), indirect cycles (A = B, B = C, C = A), and self-references (A = A + 1).
- Fix `__NOOP` not working as a macro argument (e.g. `MACRO(__NOOP)`, `<m>(__NOOP)`) (fixes #118).
- Fix deadlock when compile-time evaluated constants are passed as macro arguments (fixes #119).
  - The compiler previously hung when passing constants (e.g., `#define constant C2 = [C1]`) as macro arguments.

## [1.5.0] - 2025-11-02
- **Breaking**: Bracket notation `[CONSTANT_NAME]` is now required for referencing constants in arithmetic expressions and for-loop bounds (fixes #115).
  - Example: `#define constant RESULT = [A] + [B]` (was: `A + B`)
  - This follow the Huff language convention for constant values using brackets.
  - Applies to: constant definitions with arithmetic expressions, for-loop bounds (`for(i in [START]..[END])`), and for-loop step values.
  - Migration: Update code from `for(i in START..END)` to `for(i in [START]..[END])` and arithmetic expressions from `A + B` to `[A] + [B]`.

## [1.4.0] - 2025-11-02
- Add compile-time for-loops that expand during compilation.
  - Syntax: `for(variable in start..end) { body }` or `for(variable in start..end step N) { body }`
  - Support for a loop variable with `<variable>`.
    - Example: `for(i in 0..5) { <i> }` expands to `0x00 0x01 0x02 0x03 0x04`
- Add `__NOOP` builtin constant that generates no bytecode (fixes #111).
  - Can be used e.g. for optional macro arguments `MACRO(__NOOP)`.
- Add `__ASSERT_PC(<literal>|<constant>)` builtin function for compile-time bytecode position assertions.
  - Useful for ensuring `JUMPDEST` are at expected offsets.

## [1.3.10] - 2025-11-01
- Fix macro argument scoping to prevent arguments from leaking into nested macros that don't receive them (fixes #108).
- Support the new opcode CLZ (Count Leading Zeros) introduced in the Osaka upgrade.
  - See: https://eips.ethereum.org/EIPS/eip-7939.
- Add new error handling for opcodes that are not available in the selected EVM version.

## [1.3.9] - 2025-10-18
- Add arithmetic support for constants with operators: `+`, `-`, `*`, `/`, `%`, and negation.
  - Example: `#define constant SUM = 0x01 + 0x02 // Results in 0x03`

## [1.3.8] - 2025-10-11
- Fix constant validation to allow numbers in constant names (not first char) (e.g., `VALUE_V1`).
- Update foundry to v1.4.0.

## [1.3.7] - 2025-09-02
- Fix parsing of first-class macro invocations inside label definitions (fixes #103).

## [1.3.6] - 2025-08-30
- Fix parsing of nested first-class macro argument invocations like `<m>(<a>())` (fixes #96).
- Fix infinite loop when compiling nested first-class macro invocations by resolving arguments at invocation time (fixes #98).
- Fix label resolution in sibling scopes when labels are passed through nested macro invocations (fixes #97).

## [1.3.5] - 2025-08-23
- Fix invoking nested first-class macro with parameters (`<arg>()` syntax) (fixes #94).

## [1.3.4] - 2025-08-16
- Fix TypeScript definitions to use `Map<string, T>` types matching runtime behavior with ES2015+ support.

## [1.3.3] - 2025-08-16
- Add `--flattened-source` CLI flag to output the flattened source code (with all includes resolved).
- Add source code display in debugger with proper multi-file support.
- Improve TypeScript definitions for WASM/JS package with proper types instead of `any`.

## [1.3.2] - 2025-08-14
- Standardize span convention to use exclusive end positions (following Rust Range convention).
  - All spans now use `start..end` where `end` is exclusive (points after the last character).
- Fix source mapping to correctly handle nested macro expansions.
  - Spans now point to actual opcodes in macro definitions, not invocations.

## [1.3.1] - 2025-08-14
- Add constructor and runtime source maps in Artifact structure.
- Remove UUID field from FileSource struct for better WASM compatibility.
- Fix span end to be inclusive at the end.

## [1.3.0] - 2025-08-12
- Update rust to 1.89 and dependencies to the latest version.
- **Breaking**: Implement proper label scoping to prevent label overwriting in macro invocations. (fixes #82)
  - Each macro invocation now has its own label scope.
  - Duplicate labels within the same scope are properly detected and reported.
  - Label shadowing across different scopes is supported.
  - Fixes issue where multiple invocations of the same macro would cause all jumps to target the last label definition.
- Fix nested macro invocation with labels causing panic. (fixes #77)
  - Correctly handle bytecode offset tracking when macros are expanded as arguments.
- Handle circular macro recursion and prevent stack overflow. (fixes #75)
  - Add detection for circular macro invocations with clear error messages.
- Implement first-class macro arguments. (fixes #41)
  - Macros can now be passed as arguments to other macros.
  - New syntax: `<arg>()` to invoke a macro passed as an argument.

## [1.2.0] - 2025-07-16
- Fix table instance propagation in nested macro calls (fixes #76).
- **Breaking**: Fix resolve nested macro argument evaluation order (fixes #80).
  -	The evaluation order of macro arguments is now left-to-right and no longer evaluates the most deeply nested macro first.
- Update dependencies to the latest version.

## [1.1.14] - 2025-06-17
- Fix using correct chain id for transactions in test runner.

## [1.1.13] - 2025-06-14
- Update dependencies to the latest version.
- Fix nested macro argument resolution (fixes #60, #48).
- Fix label resolution for macros passed as arguments (fixes #62).
- Fix macro argument scoping and execution order (fixes #50).

## [1.1.12] - 2025-05-30
- Clean release after CI fixes.

## [1.1.11] - 2025-05-30
- Update rust to 1.87.

## [1.1.10] - 2025-05-30
- Remove `AUTH` and `AUTHCALL` opcodes since EIP-3074 was withdrawn from Pectra.
  - See: https://github.com/ethereum/EIPs/pull/9771

## [1.1.9] - 2025-05-29
- Hotfix to get `huff-js` wasm compiling.

## [1.1.8] - 2025-05-29
- Convert context to a list of contexts to allow for nested contexts in lexing.
- Make Prague the default EVM version.
- Update `revm` and `foundry` to the latest version.
- Add `AUTH` and `AUTHCALL` opcodes to the code table.
- Remove EOF opcodes from the code table.

## [1.1.7] - 2025-03-30
- Throw error if the argument count for a macro call is not equal to the macro definition (Fixes: #49).
- Fix error where an opcode could not be handled as second argument in a macro call (Fixes: #50).
- Release `huff-neo-js` to npm.

## [1.1.6] - 2025-03-29
- Throw an error if an argument (e.g. `<arg>`) is used but not defined (Fixes: #46).
- **Breaking**: Disallow the use of the same name for a macro, test, or fn (Fixes: #53).
- Throw an error if an included file is not found in a nested include (Fixes: #51).
- Fix bug where 0x00 as argument is not rendered as PUSH0 (Fixes: #52).

## [1.1.5] - 2025-03-19
- Support nesting of macro calls e.g. `MACRO1(MACRO2(0x1, 0x2), 0x3)`. (See: #40)
  - Thank you very much, @Mouradif, for the contribution!

## [1.1.4] - 2025-03-17
- Update dependencies to the latest version.

## [1.1.3] - 2025-02-21
- Add EOF opcodes.
- Add EVM version entry for `Prague` and `Osaka`.
- Fix duplicate code tables in bytecode #37.

## [1.1.2] - 2025-02-06
- Update to the latest `revm` and `foundry` versions.
- Remove parameters without effect from `test` that have been added from Foundry.

## [1.1.1] - 2025-02-02
- Update dependencies to the latest version.

## [1.1.0] - 2025-02-02
- Support for constants in code tables.
- Use correct code line for error messages in code tables for built-ins.
- Switch to Foundry's print function for trace logs.
- Allow using `--target-address` to specify the contract address during a test.
- Disable base fee check for tests.
- Allow uneven bytes for code tables e.g. `0x1` is valid and results in `0x01` bytecode.
- Introduce new lexer token type `Bytes`, as not all hex should be parsed to bytes32.
  - For constants in code tables, the bytes are copied as defined with e.g. leading zeros.
  - For all other cases, leading zeros are removed and the smallest push operation is used.
- New built-in function `__LEFTPAD` to a pad a hex input or a function result in a code table to the left in 32 bytes.
  - The function can only be used in a code table.
  - Example: `__LEFTPAD(0x123)` -> `0000000000000000000000000000000000000000000000000000000000000123`
- Allow to pass a constant as a parameter to `__RIGHTPAD` or `__LEFTPAD`.
  - Example: `__RIGHTPAD([CONST])`
- Allow to use built-in functions in constant assignment.
  - Example: `#define constant FUNC_TEST = __FUNC_SIG("test(uint256)")`
  - This solves the issue to define functions with the same name but different arguments.

## [1.0.10] - 2025-01-31
- Add windows binary to the release.
- Add linux binary build with `musl` to the release.
  - This can be helpful for e.g. outdated glibc version in a Docker container.
- Revert static linking for the linux binary.

## [1.0.9] - 2025-01-31
- Use static linking for the linux binary.
  - This resolves issues when `hnc` is on a linux with a different glibc version.

## [1.0.8] - 2025-01-29
- Support built-in function calls in code table (`#define table`) body.
  - Supported are `__BYTES`, `__FUNC_SIG`, and `__RIGHTPAD`.

## [1.0.7] - 2025-01-29
- Add built-in macros for converting a string to bytes and push it to the stack.
  - `__BYTES("hello")` -> `PUSH5 0x68656c6c6f`
  - This can also be used here: `__RIGHTPAD(__BYTES("hello"))`.

## [1.0.6] - 2025-01-28
- Allow to use `--debug` for reverting contracts.
- Refactored parsing for ABI and build-in argument.
  - This is the first step to push more steps into the lexing phase. 
- Extend parsing to allow `__FUNC_SIG` inside of `__RIGHTPAD`.
  - Example: `__RIGHTPAD(__FUNC_SIG('transfer(address,uint256)'))`.

## [1.0.5] - 2025-01-27
- Use foundry's debugger for `--debug` flag.

## [1.0.4] - 2025-01-27
- Rewrite the Huff test module to use `anvil` and `forge` features from `foundry` to fork the mainnet.
  - This is experimental, and there will be some breaking changes.
- Allow printing logs with `-vvv` and call traces for tests with `-vvvv`.
- Add `forge` EVM feature flags for testing.
  - **Known issues**: The CLI reports more features than are actually available.
- **Breaking**: Remove the Huff cheat code for logging.
  - The `foundry` `console.log` should now be used.
- **Breaking**: Remove logs from the test JSON output for now.
- Fix error reporting for invalid literals during lexing in the test command.
- Add `Cancun` as an EVM version and make it the default.
- **Breaking**: The `-f` flag for formatting the output is now replaced with the fork URL. Please use `--format` instead.
- Tokio is now used for the test runner to be able to use the db backend from `foundry`.

## [1.0.3] - 2025-01-12
- Remove huff-examples submodule
- Fix invalid error mapping for import with unmatched jump labels
- Print unmatched jump labels

## [1.0.2] - 2025-01-11
- Use latest stable Rust version 1.84
- Report error for invalid hex literals `0x0x`
- Improve lexer performance by 1-2% by removing unnecessary cloning
- Allow to use same name for test and macro or fn

## [1.0.1] - 2025-01-10
- Validate that a constant hex literal is not longer than 32 bytes
- New flatten source algo to determine spans
- Fix all errors related to invalid source code mapping
- Limit label duplicate check to containing macro and file

## [1.0.0] - 2025-01-09
- First stable release of `huff-neo`
- Compiler binary is now `hnc` instead of `huffc`
- Update all dependencies to the latest version
- Restructure to a modern crate structure
- Replace `ethers` with `alloy`
- Remove spinner animation [#4](https://github.com/cakevm/huff-neo/pull/4)
- Fix relative position error for [#6](https://github.com/cakevm/huff-neo/pull/6)
  - Currently, this still fails for nested imports
- Replace `tiny-keccak` with the alloy version
- Add error for duplicate labels in the same macro [#7](https://github.com/cakevm/huff-neo/pull/7)
- Fix recursive error for empty import e.g. `#include ""`
- Fix error for nested imports with reoccurring imports

## [0.0.4] - 2025-01-09
- Improve error handling

## [0.0.3] - 2025-01-09
- Initial release of `huff-neo`