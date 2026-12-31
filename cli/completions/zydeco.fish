# Print an optspec for argparse to handle cmd's options that are independent of any subcommand.
function __fish_zydeco_global_optspecs
    string join \n h/help V/version
end

function __fish_zydeco_needs_command
    # Figure out if the current invocation already has a command.
    set -l cmd (commandline -opc)
    set -e cmd[1]
    argparse -s (__fish_zydeco_global_optspecs) -- $cmd 2>/dev/null
    or return
    if set -q argv[1]
        # Also print the command, so this can be used to figure out what it is.
        echo $argv[1]
        return 1
    end
    return 0
end

function __fish_zydeco_using_subcommand
    set -l cmd (__fish_zydeco_needs_command)
    test -z "$cmd"
    and return 1
    contains -- $cmd[1] $argv
end

complete -c zydeco -n "__fish_zydeco_needs_command" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_needs_command" -s V -l version -d 'Print version'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "show" -d 'List the project\'s packages and relationships without checking or executing code'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "passes" -d 'List optional compiler passes and SPS fragments, or explain a selected SPS plan'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "fmt" -d 'Format Zydeco source files in place'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "run" -d 'Run a zydeco program'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "check" -d 'Check a source package and its code dependencies, including its declared executable role'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "test" -d 'Run explicitly selected test packages with empty stdin'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "repl" -d 'Start the declaration-free terminal REPL'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "trace" -d 'Write every program on the way through the compiler, and where its nodes came from, as lines of JSON'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "build" -d 'Build a Zydeco program for the selected target'
complete -c zydeco -n "__fish_zydeco_needs_command" -f -a "help" -d 'Print this message or the help of the given subcommand(s)'
complete -c zydeco -n "__fish_zydeco_using_subcommand show" -s p -l pkg -l package -d 'Select declared packages by name; omit to list all packages' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand show" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_using_subcommand passes" -l sps-passes -d 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand passes" -l sps-fragment -d 'Select the SPS fragment produced by lowering' -r -f -a "full\t'Name each pushed frame with a stack let'
br\t'Branch-join shares the waiting stack across all arms of a split (default)'
dup\t'Copy the waiting stack into each arm without stack lets'"
complete -c zydeco -n "__fish_zydeco_using_subcommand passes" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c zydeco -n "__fish_zydeco_using_subcommand fmt" -l check -d 'Report files that would change without writing them, and exit unsuccessfully when at least one file would change'
complete -c zydeco -n "__fish_zydeco_using_subcommand fmt" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_using_subcommand run" -s p -l pkg -l package -d 'Select declared packages by name; repeat for multiple packages' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand run" -s t -l target -d 'Execution backend' -r -f -a "interpreter\t''
exe\t''
wasm-sps\t''"
complete -c zydeco -n "__fish_zydeco_using_subcommand run" -s r -l runtime-dir -d 'Native runtime sources that replace the built-in runtime, used by exe' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand run" -l link-library -d 'Resolve a compiled library through its checked artifact manifest (repeatable)' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand run" -l dry -d 'Dry run (don\'t execute)'
complete -c zydeco -n "__fish_zydeco_using_subcommand run" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_using_subcommand check" -s p -l pkg -l package -d 'Select declared packages by name; repeat for multiple packages' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand check" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_using_subcommand test" -s p -l pkg -l package -d 'Select declared packages by name; repeat for multiple packages' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand test" -s t -l target -d 'Execution backend or all; repeat to test multiple backends in order' -r -f -a "interpreter\t''
exe\t''
wasm-sps\t''
all\t''"
complete -c zydeco -n "__fish_zydeco_using_subcommand test" -s r -l runtime-dir -d 'Native runtime sources that replace the built-in runtime, used by exe' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand test" -l link-library -d 'Resolve a compiled library through its checked artifact manifest (repeatable)' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand test" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_using_subcommand repl" -s h -l help -d 'Print help'
complete -c zydeco -n "__fish_zydeco_using_subcommand trace" -l sps-passes -d 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand trace" -l sps-fragment -d 'Select the SPS fragment produced by lowering' -r -f -a "full\t'Name each pushed frame with a stack let'
br\t'Branch-join shares the waiting stack across all arms of a split (default)'
dup\t'Copy the waiting stack into each arm without stack lets'"
complete -c zydeco -n "__fish_zydeco_using_subcommand trace" -l stdin -d 'Read the text of FILE from standard input; the file need not exist'
complete -c zydeco -n "__fish_zydeco_using_subcommand trace" -l run -d 'Run every program as well: for a moment, and without files, raw memory, or foreign code'
complete -c zydeco -n "__fish_zydeco_using_subcommand trace" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -s p -l pkg -l package -d 'Select declared packages by name; repeat for multiple packages' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l target-os -d 'Target OS (defaults to host OS)' -r -f -a "linux\t''
macos\t''"
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l target-arch -d 'Target architecture (defaults to host architecture)' -r -f -a "x86-64\t''
aarch64\t''"
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -s t -l target -d 'Target backend' -r -f -a "zir\t''
object\t''
staticlib\t''
sharedlib\t''
wasm-sps\t''
exe\t''"
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l representation -d 'Local representation policy for native, ZASM, and Wasm targets' -r -f -a "boxed\t''
direct\t''
local\t''
shared\t''"
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l sps-passes -d 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved' -r
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l sps-fragment -d 'Select the SPS fragment produced by lowering' -r -f -a "full\t'Name each pushed frame with a stack let'
br\t'Branch-join shares the waiting stack across all arms of a split (default)'
dup\t'Copy the waiting stack into each arm without stack lets'"
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -s b -l build-dir -d 'Build Directory' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -s r -l runtime-dir -d 'Native runtime sources that replace the built-in runtime' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l link-library -d 'Resolve a compiled library through its checked artifact manifest (repeatable)' -r -F
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l trace-passes -d 'Trace each selected SPS pass and its execution time on stderr'
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l verify-passes -d 'Verify SPS invariants before and after each selected pass'
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l dump-passes -d 'Print SPS IR before and after each selected pass on stderr'
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -l disposable -d 'Keep only the executable, for programs that are soon deleted'
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -s x -l execute -d 'Run the program after building'
complete -c zydeco -n "__fish_zydeco_using_subcommand build" -s h -l help -d 'Print help (see more with \'--help\')'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "show" -d 'List the project\'s packages and relationships without checking or executing code'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "passes" -d 'List optional compiler passes and SPS fragments, or explain a selected SPS plan'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "fmt" -d 'Format Zydeco source files in place'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "run" -d 'Run a zydeco program'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "check" -d 'Check a source package and its code dependencies, including its declared executable role'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "test" -d 'Run explicitly selected test packages with empty stdin'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "repl" -d 'Start the declaration-free terminal REPL'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "trace" -d 'Write every program on the way through the compiler, and where its nodes came from, as lines of JSON'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "build" -d 'Build a Zydeco program for the selected target'
complete -c zydeco -n "__fish_zydeco_using_subcommand help; and not __fish_seen_subcommand_from show passes fmt run check test repl trace build help" -f -a "help" -d 'Print this message or the help of the given subcommand(s)'
