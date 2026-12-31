
use builtin;
use str;

set edit:completion:arg-completer[zydeco] = {|@words|
    fn spaces {|n|
        builtin:repeat $n ' ' | str:join ''
    }
    fn cand {|text desc|
        edit:complex-candidate $text &display=$text' '(spaces (- 14 (wcswidth $text)))$desc
    }
    var command = 'zydeco'
    for word $words[1..-1] {
        if (str:has-prefix $word '-') {
            break
        }
        set command = $command';'$word
    }
    var completions = [
        &'zydeco'= {
            cand -h 'Print help'
            cand --help 'Print help'
            cand -V 'Print version'
            cand --version 'Print version'
            cand show 'List the project''s packages and relationships without checking or executing code'
            cand passes 'List optional compiler passes and SPS fragments, or explain a selected SPS plan'
            cand fmt 'Format Zydeco source files in place'
            cand run 'Run a zydeco program'
            cand check 'Check a source package and its code dependencies, including its declared executable role'
            cand test 'Run explicitly selected test packages with empty stdin'
            cand repl 'Start the declaration-free terminal REPL'
            cand trace 'Write every program on the way through the compiler, and where its nodes came from, as lines of JSON'
            cand build 'Build a Zydeco program for the selected target'
            cand help 'Print this message or the help of the given subcommand(s)'
        }
        &'zydeco;show'= {
            cand -p 'Select declared packages by name; omit to list all packages'
            cand --pkg 'Select declared packages by name; omit to list all packages'
            cand --package 'Select declared packages by name; omit to list all packages'
            cand -h 'Print help'
            cand --help 'Print help'
        }
        &'zydeco;passes'= {
            cand --sps-passes 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved'
            cand --sps-fragment 'Select the SPS fragment produced by lowering'
            cand -h 'Print help (see more with ''--help'')'
            cand --help 'Print help (see more with ''--help'')'
        }
        &'zydeco;fmt'= {
            cand --check 'Report files that would change without writing them, and exit unsuccessfully when at least one file would change'
            cand -h 'Print help'
            cand --help 'Print help'
        }
        &'zydeco;run'= {
            cand -p 'Select declared packages by name; repeat for multiple packages'
            cand --pkg 'Select declared packages by name; repeat for multiple packages'
            cand --package 'Select declared packages by name; repeat for multiple packages'
            cand -t 'Execution backend'
            cand --target 'Execution backend'
            cand -r 'Native runtime sources that replace the built-in runtime, used by exe'
            cand --runtime-dir 'Native runtime sources that replace the built-in runtime, used by exe'
            cand --link-library 'Resolve a compiled library through its checked artifact manifest (repeatable)'
            cand --dry 'Dry run (don''t execute)'
            cand -h 'Print help'
            cand --help 'Print help'
        }
        &'zydeco;check'= {
            cand -p 'Select declared packages by name; repeat for multiple packages'
            cand --pkg 'Select declared packages by name; repeat for multiple packages'
            cand --package 'Select declared packages by name; repeat for multiple packages'
            cand -h 'Print help'
            cand --help 'Print help'
        }
        &'zydeco;test'= {
            cand -p 'Select declared packages by name; repeat for multiple packages'
            cand --pkg 'Select declared packages by name; repeat for multiple packages'
            cand --package 'Select declared packages by name; repeat for multiple packages'
            cand -t 'Execution backend or all; repeat to test multiple backends in order'
            cand --target 'Execution backend or all; repeat to test multiple backends in order'
            cand -r 'Native runtime sources that replace the built-in runtime, used by exe'
            cand --runtime-dir 'Native runtime sources that replace the built-in runtime, used by exe'
            cand --link-library 'Resolve a compiled library through its checked artifact manifest (repeatable)'
            cand -h 'Print help'
            cand --help 'Print help'
        }
        &'zydeco;repl'= {
            cand -h 'Print help'
            cand --help 'Print help'
        }
        &'zydeco;trace'= {
            cand --sps-passes 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved'
            cand --sps-fragment 'Select the SPS fragment produced by lowering'
            cand --stdin 'Read the text of FILE from standard input; the file need not exist'
            cand --run 'Run every program as well: for a moment, and without files, raw memory, or foreign code'
            cand -h 'Print help (see more with ''--help'')'
            cand --help 'Print help (see more with ''--help'')'
        }
        &'zydeco;build'= {
            cand -p 'Select declared packages by name; repeat for multiple packages'
            cand --pkg 'Select declared packages by name; repeat for multiple packages'
            cand --package 'Select declared packages by name; repeat for multiple packages'
            cand --target-os 'Target OS (defaults to host OS)'
            cand --target-arch 'Target architecture (defaults to host architecture)'
            cand -t 'Target backend'
            cand --target 'Target backend'
            cand --representation 'Local representation policy for native, ZASM, and Wasm targets'
            cand --sps-passes 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved'
            cand --sps-fragment 'Select the SPS fragment produced by lowering'
            cand -b 'Build Directory'
            cand --build-dir 'Build Directory'
            cand -r 'Native runtime sources that replace the built-in runtime'
            cand --runtime-dir 'Native runtime sources that replace the built-in runtime'
            cand --link-library 'Resolve a compiled library through its checked artifact manifest (repeatable)'
            cand --trace-passes 'Trace each selected SPS pass and its execution time on stderr'
            cand --verify-passes 'Verify SPS invariants before and after each selected pass'
            cand --dump-passes 'Print SPS IR before and after each selected pass on stderr'
            cand --disposable 'Keep only the executable, for programs that are soon deleted'
            cand -x 'Run the program after building'
            cand --execute 'Run the program after building'
            cand -h 'Print help (see more with ''--help'')'
            cand --help 'Print help (see more with ''--help'')'
        }
        &'zydeco;help'= {
            cand show 'List the project''s packages and relationships without checking or executing code'
            cand passes 'List optional compiler passes and SPS fragments, or explain a selected SPS plan'
            cand fmt 'Format Zydeco source files in place'
            cand run 'Run a zydeco program'
            cand check 'Check a source package and its code dependencies, including its declared executable role'
            cand test 'Run explicitly selected test packages with empty stdin'
            cand repl 'Start the declaration-free terminal REPL'
            cand trace 'Write every program on the way through the compiler, and where its nodes came from, as lines of JSON'
            cand build 'Build a Zydeco program for the selected target'
            cand help 'Print this message or the help of the given subcommand(s)'
        }
        &'zydeco;help;show'= {
        }
        &'zydeco;help;passes'= {
        }
        &'zydeco;help;fmt'= {
        }
        &'zydeco;help;run'= {
        }
        &'zydeco;help;check'= {
        }
        &'zydeco;help;test'= {
        }
        &'zydeco;help;repl'= {
        }
        &'zydeco;help;trace'= {
        }
        &'zydeco;help;build'= {
        }
        &'zydeco;help;help'= {
        }
    ]
    $completions[$command]
}
