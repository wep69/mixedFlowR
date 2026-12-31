param(
  [Parameter(Mandatory=$true)][string]$Out,
  [ValidateSet('pilot','confirmatory')][string]$Profile='pilot',
  [string]$RBin='',
  [ValidateSet('rstan','cmdstanr')][string]$StanBackend='rstan'
)
$ErrorActionPreference = 'Stop'
$runner = Join-Path $PSScriptRoot 'validate_release.py'
$python = Get-Command py -ErrorAction SilentlyContinue
$arguments = @($runner,'--out',$Out,'--profile',$Profile,'--stan-backend',$StanBackend)
if ($RBin) { $arguments += @('--r-bin',$RBin) }
if ($python) { & $python.Source -3 @arguments } else { & python @arguments }
exit $LASTEXITCODE
