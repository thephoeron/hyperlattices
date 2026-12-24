# tests/tools/run-tests-lispworks.ps1

# Copyright (c) 2023--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
# Released under the MIT License. See hyperlattices/LICENSE for more information.

# Runs hyperlattices's test suites with LispWorks on Windows, the way CI runs
# them with the other Lisps: it starts the Lisp on
# .github/ci/run-tests.lisp from the top of this checkout.  From there:
#
#   powershell -NoProfile -ExecutionPolicy Bypass -File tests/tools/run-tests-lispworks.ps1
#
# or the same with pwsh, with these options:
#
#   -Lisp      which Lisp: lispworks (the default), or sbcl, which CI uses
#              to check this script
#   -Program   the program that starts it (lw81.exe by default for
#              LispWorks, sbcl for SBCL), found on the PATH
#
# The Lisp needs Quicklisp in quicklisp\ under the folder that the Lisp's
# USER-HOMEDIR-PATHNAME names, with cl-falsify in
# quicklisp\local-projects\, as docs/testing.md says.
#
# It shows what the Lisp printed, then prints PASS or FAIL with the
# reason, and then LISPWORKS-TESTS-PASSED with exit status 0, or
# LISPWORKS-TESTS-FAILED with exit status 1. The tests pass when the Lisp
# prints HYPERLATTICES-TESTS-PASSED on a line of its own and ends with
# status 0. It reads the Lisp's output line by line, so CR LF and LF read
# alike.
#
# The other scripts in tests/tools/ are Common Lisp.  This one is PowerShell
# because it starts the Lisp itself, from Windows.

param(
  [ValidateSet('lispworks', 'sbcl')]
  [string]$Lisp = 'lispworks',
  [string]$Program = ''
)

$ErrorActionPreference = 'Stop'

$checkout = Split-Path -Parent (Split-Path -Parent (Split-Path -Parent $MyInvocation.MyCommand.Path))
$script = Join-Path (Join-Path (Join-Path $checkout '.github') 'ci') 'run-tests.lisp'
$pass_line = 'HYPERLATTICES-TESTS-PASSED'

if (-not $Program) { $Program = @{ lispworks = 'lw81.exe'; sbcl = 'sbcl' }[$Lisp] }
$options = switch ($Lisp) {
  'lispworks' { @('-init', '-', '-siteinit', '-', '-build', $script) }
  # SBCL on Windows starts with 1 GB, which is too little: see docs/testing.md.
  'sbcl'      { @('--dynamic-space-size', '4GB', '--non-interactive', '--no-userinit', '--load', $script) }
}

# The lines of TEXT, with CR LF, CR alone and LF all ending a line.
function Lines-Of([string]$text) {
  if ($text -eq '') { return ,@() }
  $parts = $text -split "`r`n|`r|`n"
  if ($text -match "(`r`n|`r|`n)$") { $parts = $parts[0..($parts.Count - 2)] }
  ,@($parts)
}

function Finish([bool]$passed, [string]$reason) {
  if ($passed) {
    Write-Output "PASS $reason"
    Write-Output 'LISPWORKS-TESTS-PASSED'
    exit 0
  } else {
    Write-Output "FAIL $reason"
    Write-Output 'LISPWORKS-TESTS-FAILED'
    exit 1
  }
}

if (-not (Get-Command $Program -ErrorAction SilentlyContinue)) {
  Finish $false "no program $Program on the PATH to start $Lisp with"
}

$passed = $false
$reason = ''
try {
  $quoted = $options | ForEach-Object {
    if ($_ -match '[\s"]') { '"' + ($_ -replace '(\\*)"', '$1$1\"' -replace '(\\+)$', '$1$1') + '"' } else { $_ }
  }
  Write-Output "Running $script with $Lisp ($Program)"
  # The Lisp reads nothing, and what it prints on standard output and
  # standard error is read as UTF-8, both at once, so that neither pipe
  # fills and stops it.
  $info = New-Object System.Diagnostics.ProcessStartInfo
  $info.FileName = (Get-Command $Program).Source
  $info.Arguments = $quoted -join ' '
  $info.WorkingDirectory = $checkout
  $info.UseShellExecute = $false
  $info.RedirectStandardInput = $true
  $info.RedirectStandardOutput = $true
  $info.RedirectStandardError = $true
  $info.StandardOutputEncoding = [System.Text.Encoding]::UTF8
  $info.StandardErrorEncoding = [System.Text.Encoding]::UTF8
  $process = [System.Diagnostics.Process]::Start($info)
  $process.StandardInput.Close()
  $out_task = $process.StandardOutput.ReadToEndAsync()
  $err_task = $process.StandardError.ReadToEndAsync()
  $process.WaitForExit()
  $status = $process.ExitCode

  $out = Lines-Of $out_task.Result
  $err = Lines-Of $err_task.Result
  foreach ($line in $out) { Write-Output $line }
  if ($err.Count -gt 0) {
    Write-Output '--- standard error ---'
    foreach ($line in $err) { Write-Output $line }
  }

  $printed = $out -ccontains $pass_line
  if ($printed -and ($status -eq 0)) {
    $passed = $true
    $reason = "$Lisp ran the tests, printed $pass_line and ended with status 0"
  } elseif (-not $printed) {
    $reason = "$Lisp did not print $pass_line (status $status)"
  } else {
    $reason = "$Lisp printed $pass_line but ended with status $status"
  }
} catch {
  $reason = "could not run ${Lisp}: $($_.Exception.Message)"
}
Finish $passed $reason
