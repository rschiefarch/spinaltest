//! Runs small programs and looks at what they print.
use crate::shell::{Progress, Shell, PROMPT};
use crate::{hash, heap, math, Platform};
use std::cell::RefCell;
use std::rc::Rc;

#[derive(Default, Clone)]
struct Test {
    output: Rc<RefCell<String>>,
    gpio: Rc<RefCell<Vec<u32>>>,
    steps_left: Rc<RefCell<Option<u32>>>,
}

impl Platform for Test {
    fn write(&mut self, text: &str) {
        self.output.borrow_mut().push_str(text);
    }
    fn sqrt(&self, x: f32) -> f32 {
        x.sqrt()
    }
    fn cycles(&self) -> u32 {
        0
    }
    fn millis(&self) -> u32 {
        0
    }
    fn presses(&self) -> u32 {
        3
    }
    fn gpio_write(&mut self, value: u32) {
        self.gpio.borrow_mut().push(value);
    }
    fn gpio_read(&self) -> u32 {
        5
    }
    fn interrupted(&mut self) -> bool {
        let mut left = self.steps_left.borrow_mut();
        match &mut *left {
            Some(0) => {
                *left = None;
                true
            }
            Some(n) => {
                *n -= 1;
                false
            }
            None => false,
        }
    }
    fn stats(&mut self) {}
}

/// Types the lines, and returns what was printed without the prompts and the echo.
fn run_on(test: &Test, source: &str) -> String {
    let mut shell = Shell::new(test.clone());
    let mut answers = String::new();
    for line in source.lines() {
        for byte in line.bytes() {
            shell.type_byte(byte);
        }
        test.output.borrow_mut().clear();
        shell.type_byte(b'\n');
        while shell.work() != Progress::Idle {}
        let output = test.output.borrow();
        let output = output.strip_prefix('\n').unwrap();
        answers += output.strip_suffix(PROMPT).or(output.strip_suffix(". ")).expect("a prompt at the end");
    }
    answers
}

fn run(source: &str) -> String {
    run_on(&Test::default(), source)
}

#[track_caller]
fn check(source: &str, expected: &str) {
    assert_eq!(run(source).trim_end(), expected, "{source}");
}

#[test]
fn arithmetic() {
    check("1 + 2 * 3 - 4 / 2", "5");
    check("(1 + 2) * 3 % 5", "4");
    check("7 / -2; -7 % 3", "-3\n-1");
    check("2147483647 + 1", "-2147483648");
    check("0x80000000 / -1", "-2147483648");
    check("0x80000000 % -1", "0");
    check("1 << 5 | 3 ^ 1 & 7", "34");
    check("-16 >> 2; -16 >>> 28; ~5", "-4\n15\n-6");
    check("1 + 2 == 3 and not 2 > 3", "true");
    check("- - 3", "3");
    check("1 / 0", "error in line 1: division by zero");
    check("5 % 0", "error in line 1: division by zero");
}

#[test]
fn floats() {
    check("0.1 + 0.2", "0.3");
    check("1.5 * 2", "3.0");
    check("1 / 3.0", "0.33333334");
    check("1e10 * 1e30", "inf");
    check("sqrt(2); sqrt(-1)", "1.4142135\nNaN");
    check("2.5e-3; 16777217.0; 1.5e38", "0.0025\n16777216.0\n1.5e38");
    check("floor(-1.5); floor(2.7); int(-2.9); int(1e20)", "-2.0\n2.0\n-2\n2147483647");
    check("bits(1.0)", "1065353216");
    check("1.0 == 1; 0.0 == -0.0; sqrt(-1) == sqrt(-1)", "true\ntrue\nfalse");
    check("1.5 & 1", "error in line 1: '&' cannot use a float and a int");
}

#[test]
fn sine_and_cosine_are_accurate() {
    for i in -20_000..20_000 {
        let x = i as f32 * 0.00737;
        assert!((math::sin(x) as f64 - (x as f64).sin()).abs() < 2e-7, "sin {x}");
        assert!((math::cos(x) as f64 - (x as f64).cos()).abs() < 2e-7, "cos {x}");
    }
    assert!(math::sin(f32::INFINITY).is_nan());
}

#[test]
fn decimal_numbers_are_read_exactly() {
    for text in ["0.1", "3.14159", "123456.7", "9.999999", "0.000001", "1.17549e-3", "6.02214e10", "100000000.0"] {
        let (whole, rest) = text.split_once('.').unwrap();
        let (fraction, exponent) = rest.split_once('e').unwrap_or((rest, "0"));
        let ours = math::from_decimal(whole, fraction, exponent.parse().unwrap());
        assert_eq!(ours, text.parse::<f32>().unwrap(), "{text}");
    }
    assert_eq!(math::from_decimal("0", "0", 999), 0.0);
    assert_eq!(math::from_decimal("123456789012", "5", 0), 123456789012.5);
    assert_eq!(math::from_decimal("1", "", -200), 0.0);
}

#[test]
fn variables_and_control() {
    check("let x = 5\nx += 2\nx *= x\nx", "49");
    check("let n = 0\nfor i in 0..10 { if i == 3 { continue }\nif i == 6 { break }\nn += i }\nn", "12");
    check("let n = 0; while true { n += 1; if n == 7 { break } }; n", "7");
    check("for i in 3..3 { print(i) }; for i in 5..1 { print(i) }", "");
    check("for i in 0..3 { let a = i; { let a = a * 2; write(a) }; write(a) }; print()", "002142");
    check("if 1 > 2 { print(1) } else if 2 > 2 { print(2) } else { print(3) }", "3");
    check("nil or 5; 0 and 6; false and nope", "5\n6\nfalse");
    check("for a in 0..3 { for b in 0..3 { if b > a { break }; write(a * 3 + b) } }; print()", "034678");
    check("for i in 0..100 { let a = 1; let b = 2; if i % 2 == 0 { let c = 3; continue }; if i > 50 { let d = 4; break } }; 1", "1");
    check("x = 3", "error in line 1: there is no 'x'");
    check("break", "error in line 1: this is not inside a loop");
}

#[test]
fn functions() {
    check("fn fib(n) { if n < 2 { return n }\nreturn fib(n - 1) + fib(n - 2) }\nfib(15)", "610");
    check("fn even(n) { if n == 0 { return true }; return odd(n - 1) }\nfn odd(n) { if n == 0 { return false }; return even(n - 1) }\neven(90)", "true");
    check("fn add(a) { return fn(b) { return a + b } }\nlet f = add(3)\nlet g = add(10)\nf(4) + g(5)", "22");
    check("fn a(x) { return fn(y) { return fn(z) { return x * 100 + y * 10 + z } } }\na(1)(2)(3)", "123");
    check("fn outer() { fn fact(n) { if n < 2 { return 1 }; return n * fact(n - 1) }; return fact(10) }\nouter()", "3628800");
    check("fn twice(f) { return fn(x) { return f(f(x)) } }\ntwice(twice(fn(x) { return x * 2 }))(1)", "16");
    // A function that names the function around it
    check("fn f(n) { let g = fn(m) { return f(m) }; if n == 0 { return 7 }; return g(n - 1) }\nf(3)", "7");
    check("fn f() { }\nprint(f())", "nil");
    check("fn f(a) { return a }\nf()", "error in line 1: f() takes 1 argument, not 0");
    check("fn f(n) { return f(n + 1) }\nf(0)", "error in line 1: in f(): too many calls inside each other");
    check("fn f() { let n = 0; let g = fn() { n = 1 } }", "error in line 1: a function cannot change a variable of the function around it");
    check("fn f() {\n  let a = 1\n  return a + nope\n}\nf()", "error in line 3: in f(): there is no 'nope'");
    check("5()", "error in line 1: a int cannot be called");
}

#[test]
fn lists_and_maps() {
    check("let l = [3, 1, 2]\npush(l, 0)\nsort(l)\nl", "[0, 1, 2, 3]");
    check("let l = [1, 2, 3]; l[1] = 9; l[-1] += 5; l; pop(l); len(l)", "[1, 9, 8]\n8\n2");
    check("[1, [2, 3]] == [1, [2, 3]]; [1] == [2]", "true\nfalse");
    check("[1, 2] + [3]; slice([1, 2, 3, 4], 1, 3)", "[1, 2, 3]\n[2, 3]");
    check("let m = {\"b\": 1, \"a\": [1], 3: nil}\nm[\"c\"] = 2.5\nm; keys(m)", "{3: nil, \"a\": [1], \"b\": 1, \"c\": 2.5}\n[3, \"a\", \"b\", \"c\"]");
    check("let m = {}; for w in split(\"a b a c a\", \" \") { if not has(m, w) { m[w] = 0 }; m[w] += 1 }; m", "{\"a\": 3, \"b\": 1, \"c\": 1}");
    check("let m = {1: 2}; remove(m, 1); m", "2\n{}");
    check("for k in {\"x\": 1, \"y\": 2} { write(k) }; for c in \"hey\" { write(upper(c)) }; print()", "xyHEY");
    check("[1, 2][2]", "error in line 1: there is no place 2 among 2");
    check("{1: 2}[3]", "error in line 1: expected a value"); // at the start of a line, '{' begins a block
    check("let m = {1: 2}; m[3]", "error in line 1: the map has no [3]");
    check("sort([1, \"a\"])", "error in line 1: sort() cannot compare a int and a str");
    check("let l = []; push(l, l); l", "[[[[[[[[...]]]]]]]]");
}

#[test]
fn a_long_chain_is_freed_without_recursion() {
    check("let l = []; for i in 0..200000 { l = [l] }; l = nil; 1", "1");
    check("let l = nil; for i in 0..100000 { l = {0: l} }; l = nil; 1", "1");
    check("let f = nil; for i in 0..100000 { let g = f; f = fn() { return g } }; f = nil; 1", "1");
}

#[test]
fn text() {
    check(r#""a\tb\"c\\" + "d""#, "a\tb\"c\\d");
    check(r#"["a\"b\n"]"#, r#"["a\"b\n"]"#);
    check(r#"len("hello"); "hello"[1]; slice("hello", 1, 3); "a" < "b""#, "5\ne\nel\ntrue");
    check(r#"join(split("a,b,c", ","), "-"); repeat("ab", 3); ord("A"); chr(66)"#, "a-b-c\nababab\n65\nB");
    check(r#"int("42") + 1; float("-2.5"); int("x")"#, "43\n-2.5\nerror in line 1: \"x\" is not a number");
    check(r#"str(12) + str(1.5) + str([1])"#, "121.5[1]");
    check(r#"hex(255); type(1.0); type(print)"#, "000000ff\nfloat\nfn");
    check(r#""abc"#, "error in line 1: this text has no closing quote");
    check(r#"1 + "a""#, "error in line 1: '+' cannot use a int and a str");
}

#[test]
fn lines_and_brackets() {
    check("let a = [1,\n2,\n3]\na", "[1, 2, 3]");
    check("fn f() {\n  let a = 1\n  -a\n  [a]\n  return a\n}\nf()", "1");
    check("let x = (1\n+ 2)\nx", "3");
    check("1 +", "error in line 1: something is missing at the end");
    check("1 + 2 = 3", "error in line 1: this cannot be assigned to");
    check("1 and x = 3", "error in line 1: this cannot be assigned to");
    check("$", "error in line 1: unexpected character '$'");
    check(&("(".repeat(100) + "1" + &")".repeat(100)), "error in line 1: nested too deeply");
    check("# nothing\n1 # one", "1");
}

#[test]
fn editing_a_line() {
    check("12x\x7f3", "123");
    check("junk\x035", "5");
}

#[test]
fn pins_and_interruption() {
    let test = Test::default();
    assert_eq!(run_on(&test, "for i in 0..3 { gpio(1 << i) }; pins()").trim_end(), "5");
    assert_eq!(*test.gpio.borrow(), [1, 2, 4]);
    assert_eq!(run_on(&test, "presses()").trim_end(), "3");
    *test.steps_left.borrow_mut() = Some(1000);
    assert_eq!(run_on(&test, "while true { }\n1").trim_end(), "error in line 1: interrupted\n1");
}

#[test]
fn a_program_runs_in_slices() {
    let mut shell = Shell::new(Test::default());
    for byte in b"fn f(n) { for i in 0..n { let x = i }; sleep(20); return n }\nf(1000) + 1\n" {
        assert!(matches!(shell.work(), Progress::Idle));
        shell.type_byte(*byte);
        if *byte == b'\n' && matches!(shell.work(), Progress::Busy) {
            let (mut slices, mut slept) = (1, 0);
            loop {
                match shell.work() {
                    Progress::Idle => break,
                    Progress::Busy => slices += 1,
                    Progress::Sleep(millis) => slept += millis,
                }
            }
            assert!(slices > 20, "{slices}");
            assert_eq!(slept, 20);
        }
    }
    assert!(shell.vm.platform.output.borrow().ends_with("\n1001\n> "));
}

/// The examples from the standard, and lengths around the edges of a block against another implementation.
#[test]
fn hashes() {
    check("sha256(\"\")", "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
    check("sha256(\"abc\")", "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
    check(
        "sha256(\"abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq\")",
        "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1",
    );
    assert_eq!(hash::crc32(b"123456789"), 0xcbf43926);
}

/// Allocates and frees at random. Every piece is filled with its own number, so that an overlap shows.
#[test]
fn the_heap() {
    use core::alloc::Layout;
    let mut memory = vec![0u64; 8 * 1024];
    let start = memory.as_mut_ptr() as usize;
    let mut heap = heap::Heap::empty();
    #[allow(unsafe_code)]
    // SAFETY: `memory` lives to the end of this test and is not touched in any other way.
    unsafe {
        heap.init(start, start + 64 * 1024);
        let mut random = 1u32;
        let mut next = move || {
            random ^= random << 13;
            random ^= random >> 17;
            random ^= random << 5;
            random as usize
        };
        let mut pieces: Vec<(*mut u8, Layout, u8)> = Vec::new();
        let (mut refused, mut used) = (0, 0);
        for i in 0..200_000 {
            // Phases of growing and shrinking
            if next() % 100 < if i / 20_000 % 2 == 0 { 60 } else { 40 } {
                let size = if next() % 4 == 0 { next() % 2000 } else { next() % 80 };
                let layout = Layout::from_size_align(size, 1 << (next() % 4)).unwrap();
                let piece = heap.allocate(layout);
                if piece.is_null() {
                    refused += 1;
                    continue;
                }
                assert!(piece as usize >= start && piece as usize + size <= start + 64 * 1024);
                assert_eq!(piece as usize % layout.align(), 0);
                piece.write_bytes(i as u8, size);
                used += size.max(1).next_multiple_of(heap::GRANULE);
                pieces.push((piece, layout, i as u8));
            } else if !pieces.is_empty() {
                let (piece, layout, mark) = pieces.swap_remove(next() % pieces.len());
                for k in 0..layout.size() {
                    assert_eq!(*piece.add(k), mark);
                }
                heap.free(piece, layout);
                used -= layout.size().max(1).next_multiple_of(heap::GRANULE);
            }
            assert_eq!(heap.used(), used);
        }
        assert!(refused > 0, "the test should also fill the heap");
        for (piece, layout, _) in pieces {
            heap.free(piece, layout);
        }
    }
    assert_eq!(heap.used(), 0);
    assert_eq!(heap.free_pieces(), [64 * 1024], "all of it is one piece again");
}
