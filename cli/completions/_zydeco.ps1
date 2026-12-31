
using namespace System.Management.Automation
using namespace System.Management.Automation.Language

Register-ArgumentCompleter -Native -CommandName 'zydeco' -ScriptBlock {
    param($wordToComplete, $commandAst, $cursorPosition)

    $commandElements = $commandAst.CommandElements
    $command = @(
        'zydeco'
        for ($i = 1; $i -lt $commandElements.Count; $i++) {
            $element = $commandElements[$i]
            if ($element -isnot [StringConstantExpressionAst] -or
                $element.StringConstantType -ne [StringConstantType]::BareWord -or
                $element.Value.StartsWith('-') -or
                $element.Value -eq $wordToComplete) {
                break
        }
        $element.Value
    }) -join ';'

    $completions = @(switch ($command) {
        'zydeco' {
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('-V', '-V ', [CompletionResultType]::ParameterName, 'Print version')
            [CompletionResult]::new('--version', '--version', [CompletionResultType]::ParameterName, 'Print version')
            [CompletionResult]::new('show', 'show', [CompletionResultType]::ParameterValue, 'List the project''s packages and relationships without checking or executing code')
            [CompletionResult]::new('passes', 'passes', [CompletionResultType]::ParameterValue, 'List optional compiler passes and SPS fragments, or explain a selected SPS plan')
            [CompletionResult]::new('fmt', 'fmt', [CompletionResultType]::ParameterValue, 'Format Zydeco source files in place')
            [CompletionResult]::new('run', 'run', [CompletionResultType]::ParameterValue, 'Run a zydeco program')
            [CompletionResult]::new('check', 'check', [CompletionResultType]::ParameterValue, 'Check a source package and its code dependencies, including its declared executable role')
            [CompletionResult]::new('test', 'test', [CompletionResultType]::ParameterValue, 'Run explicitly selected test packages with empty stdin')
            [CompletionResult]::new('repl', 'repl', [CompletionResultType]::ParameterValue, 'Start the declaration-free terminal REPL')
            [CompletionResult]::new('trace', 'trace', [CompletionResultType]::ParameterValue, 'Write every program on the way through the compiler, and where its nodes came from, as lines of JSON')
            [CompletionResult]::new('build', 'build', [CompletionResultType]::ParameterValue, 'Build a Zydeco program for the selected target')
            [CompletionResult]::new('help', 'help', [CompletionResultType]::ParameterValue, 'Print this message or the help of the given subcommand(s)')
            break
        }
        'zydeco;show' {
            [CompletionResult]::new('-p', '-p', [CompletionResultType]::ParameterName, 'Select declared packages by name; omit to list all packages')
            [CompletionResult]::new('--pkg', '--pkg', [CompletionResultType]::ParameterName, 'Select declared packages by name; omit to list all packages')
            [CompletionResult]::new('--package', '--package', [CompletionResultType]::ParameterName, 'Select declared packages by name; omit to list all packages')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            break
        }
        'zydeco;passes' {
            [CompletionResult]::new('--sps-passes', '--sps-passes', [CompletionResultType]::ParameterName, 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved')
            [CompletionResult]::new('--sps-fragment', '--sps-fragment', [CompletionResultType]::ParameterName, 'Select the SPS fragment produced by lowering')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help (see more with ''--help'')')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help (see more with ''--help'')')
            break
        }
        'zydeco;fmt' {
            [CompletionResult]::new('--check', '--check', [CompletionResultType]::ParameterName, 'Report files that would change without writing them, and exit unsuccessfully when at least one file would change')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            break
        }
        'zydeco;run' {
            [CompletionResult]::new('-p', '-p', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--pkg', '--pkg', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--package', '--package', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('-t', '-t', [CompletionResultType]::ParameterName, 'Execution backend')
            [CompletionResult]::new('--target', '--target', [CompletionResultType]::ParameterName, 'Execution backend')
            [CompletionResult]::new('-r', '-r', [CompletionResultType]::ParameterName, 'Native runtime sources that replace the built-in runtime, used by exe')
            [CompletionResult]::new('--runtime-dir', '--runtime-dir', [CompletionResultType]::ParameterName, 'Native runtime sources that replace the built-in runtime, used by exe')
            [CompletionResult]::new('--link-library', '--link-library', [CompletionResultType]::ParameterName, 'Resolve a compiled library through its checked artifact manifest (repeatable)')
            [CompletionResult]::new('--dry', '--dry', [CompletionResultType]::ParameterName, 'Dry run (don''t execute)')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            break
        }
        'zydeco;check' {
            [CompletionResult]::new('-p', '-p', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--pkg', '--pkg', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--package', '--package', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            break
        }
        'zydeco;test' {
            [CompletionResult]::new('-p', '-p', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--pkg', '--pkg', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--package', '--package', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('-t', '-t', [CompletionResultType]::ParameterName, 'Execution backend or all; repeat to test multiple backends in order')
            [CompletionResult]::new('--target', '--target', [CompletionResultType]::ParameterName, 'Execution backend or all; repeat to test multiple backends in order')
            [CompletionResult]::new('-r', '-r', [CompletionResultType]::ParameterName, 'Native runtime sources that replace the built-in runtime, used by exe')
            [CompletionResult]::new('--runtime-dir', '--runtime-dir', [CompletionResultType]::ParameterName, 'Native runtime sources that replace the built-in runtime, used by exe')
            [CompletionResult]::new('--link-library', '--link-library', [CompletionResultType]::ParameterName, 'Resolve a compiled library through its checked artifact manifest (repeatable)')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            break
        }
        'zydeco;repl' {
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help')
            break
        }
        'zydeco;trace' {
            [CompletionResult]::new('--sps-passes', '--sps-passes', [CompletionResultType]::ParameterName, 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved')
            [CompletionResult]::new('--sps-fragment', '--sps-fragment', [CompletionResultType]::ParameterName, 'Select the SPS fragment produced by lowering')
            [CompletionResult]::new('--stdin', '--stdin', [CompletionResultType]::ParameterName, 'Read the text of FILE from standard input; the file need not exist')
            [CompletionResult]::new('--run', '--run', [CompletionResultType]::ParameterName, 'Run every program as well: for a moment, and without files, raw memory, or foreign code')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help (see more with ''--help'')')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help (see more with ''--help'')')
            break
        }
        'zydeco;build' {
            [CompletionResult]::new('-p', '-p', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--pkg', '--pkg', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--package', '--package', [CompletionResultType]::ParameterName, 'Select declared packages by name; repeat for multiple packages')
            [CompletionResult]::new('--target-os', '--target-os', [CompletionResultType]::ParameterName, 'Target OS (defaults to host OS)')
            [CompletionResult]::new('--target-arch', '--target-arch', [CompletionResultType]::ParameterName, 'Target architecture (defaults to host architecture)')
            [CompletionResult]::new('-t', '-t', [CompletionResultType]::ParameterName, 'Target backend')
            [CompletionResult]::new('--target', '--target', [CompletionResultType]::ParameterName, 'Target backend')
            [CompletionResult]::new('--representation', '--representation', [CompletionResultType]::ParameterName, 'Local representation policy for native, ZASM, and Wasm targets')
            [CompletionResult]::new('--sps-passes', '--sps-passes', [CompletionResultType]::ParameterName, 'SPS passes: default, none, or a comma-separated list; order and duplicates are preserved')
            [CompletionResult]::new('--sps-fragment', '--sps-fragment', [CompletionResultType]::ParameterName, 'Select the SPS fragment produced by lowering')
            [CompletionResult]::new('-b', '-b', [CompletionResultType]::ParameterName, 'Build Directory')
            [CompletionResult]::new('--build-dir', '--build-dir', [CompletionResultType]::ParameterName, 'Build Directory')
            [CompletionResult]::new('-r', '-r', [CompletionResultType]::ParameterName, 'Native runtime sources that replace the built-in runtime')
            [CompletionResult]::new('--runtime-dir', '--runtime-dir', [CompletionResultType]::ParameterName, 'Native runtime sources that replace the built-in runtime')
            [CompletionResult]::new('--link-library', '--link-library', [CompletionResultType]::ParameterName, 'Resolve a compiled library through its checked artifact manifest (repeatable)')
            [CompletionResult]::new('--trace-passes', '--trace-passes', [CompletionResultType]::ParameterName, 'Trace each selected SPS pass and its execution time on stderr')
            [CompletionResult]::new('--verify-passes', '--verify-passes', [CompletionResultType]::ParameterName, 'Verify SPS invariants before and after each selected pass')
            [CompletionResult]::new('--dump-passes', '--dump-passes', [CompletionResultType]::ParameterName, 'Print SPS IR before and after each selected pass on stderr')
            [CompletionResult]::new('--disposable', '--disposable', [CompletionResultType]::ParameterName, 'Keep only the executable, for programs that are soon deleted')
            [CompletionResult]::new('-x', '-x', [CompletionResultType]::ParameterName, 'Run the program after building')
            [CompletionResult]::new('--execute', '--execute', [CompletionResultType]::ParameterName, 'Run the program after building')
            [CompletionResult]::new('-h', '-h', [CompletionResultType]::ParameterName, 'Print help (see more with ''--help'')')
            [CompletionResult]::new('--help', '--help', [CompletionResultType]::ParameterName, 'Print help (see more with ''--help'')')
            break
        }
        'zydeco;help' {
            [CompletionResult]::new('show', 'show', [CompletionResultType]::ParameterValue, 'List the project''s packages and relationships without checking or executing code')
            [CompletionResult]::new('passes', 'passes', [CompletionResultType]::ParameterValue, 'List optional compiler passes and SPS fragments, or explain a selected SPS plan')
            [CompletionResult]::new('fmt', 'fmt', [CompletionResultType]::ParameterValue, 'Format Zydeco source files in place')
            [CompletionResult]::new('run', 'run', [CompletionResultType]::ParameterValue, 'Run a zydeco program')
            [CompletionResult]::new('check', 'check', [CompletionResultType]::ParameterValue, 'Check a source package and its code dependencies, including its declared executable role')
            [CompletionResult]::new('test', 'test', [CompletionResultType]::ParameterValue, 'Run explicitly selected test packages with empty stdin')
            [CompletionResult]::new('repl', 'repl', [CompletionResultType]::ParameterValue, 'Start the declaration-free terminal REPL')
            [CompletionResult]::new('trace', 'trace', [CompletionResultType]::ParameterValue, 'Write every program on the way through the compiler, and where its nodes came from, as lines of JSON')
            [CompletionResult]::new('build', 'build', [CompletionResultType]::ParameterValue, 'Build a Zydeco program for the selected target')
            [CompletionResult]::new('help', 'help', [CompletionResultType]::ParameterValue, 'Print this message or the help of the given subcommand(s)')
            break
        }
        'zydeco;help;show' {
            break
        }
        'zydeco;help;passes' {
            break
        }
        'zydeco;help;fmt' {
            break
        }
        'zydeco;help;run' {
            break
        }
        'zydeco;help;check' {
            break
        }
        'zydeco;help;test' {
            break
        }
        'zydeco;help;repl' {
            break
        }
        'zydeco;help;trace' {
            break
        }
        'zydeco;help;build' {
            break
        }
        'zydeco;help;help' {
            break
        }
    })

    $completions.Where{ $_.CompletionText -like "$wordToComplete*" } |
        Sort-Object -Property ListItemText
}
