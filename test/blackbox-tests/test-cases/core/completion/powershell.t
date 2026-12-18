PowerShell completion scripts fall back to filename completion when Dune has no
semantic completions to offer.

This test sources the generated PowerShell completion script and exercises the
completion it registered for dune.

  $ mkdir completions modules
  $ touch completions/powershell.t completions/other-file
  $ cd completions
  $ dune completion powershell > dune.ps1

Avoid telemetry, update checks, stdin reads, and inheriting large machine
module paths (such as preinstalled Azure modules on Windows CI runners).

  $ export POWERSHELL_TELEMETRY_OPTOUT=1
  $ export POWERSHELL_UPDATECHECK=Off
  $ export PSModulePath=../modules

Subcommand names are completed semantically:

  $ pwsh -NoLogo -NoProfile -NonInteractive -InputFormat None -Command '
  > . ./dune.ps1
  > (TabExpansion2 "dune runtes" 11).CompletionMatches |
  >   ForEach-Object CompletionText
  > '
  runtest

Positional arguments without semantic completions fall back to filename
completion:

  $ pwsh -NoLogo -NoProfile -NonInteractive -InputFormat None -Command '
  > . ./dune.ps1
  > (TabExpansion2 "dune runtest pow" 16).CompletionMatches |
  >   ForEach-Object { Split-Path -Leaf $_.CompletionText }
  > '
  powershell.t
