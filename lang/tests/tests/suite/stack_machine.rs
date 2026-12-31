//! The stack machine on what the generated programs of `m5_differential_cbpv` lack.

use zydeco_tests::utils::SourceProgram;

#[test]
fn library_programs_behave_the_same_in_stack_ir() {
    for path in [
        // Raw memory, and host operations that hand over more than one value.
        "tests/std/buffer.zy",
        "tests/std/memory-views.zy",
        // An exit status other than zero.
        "tests/builtin/arg-fold.zy",
        // An alias pattern.
        "tests/demos/avl-hash.zy",
        // A helper that a copied closure and the closure itself both run.
        "tests/core/shared-helper.zy",
    ] {
        SourceProgram::setup(path).test_stack_ir();
    }
}
