<#
.SYNOPSIS
    Prepara y publica una release de DAF Community Edition (Delphi-DAF/dafce).

.DESCRIPTION
    Separa la preparación (reversible: un commit en la rama de release) de la publicación
    (irreversible: merge a main, tag, push y release en GitHub). Publicar necesita gh
    autenticado con permiso de push.

    Solo publica Delphi-DAF/dafce: un repositorio que hereda este recibe el script con la
    herencia, y aquí se niega. Ese repositorio publica con el suyo.

.PARAMETER Action
    prepare, publish o help.

.PARAMETER BumpType
    major, minor o patch (solo para prepare).

.PARAMETER DryRun
    Muestra lo que se haría sin cambiar nada.

.EXAMPLE
    pwsh eng/release.ps1 prepare minor -DryRun
    pwsh eng/release.ps1 prepare minor
    pwsh eng/release.ps1 publish -DryRun
    pwsh eng/release.ps1 publish
#>

param(
    [Parameter(Position=0)]
    [ValidateSet('prepare', 'publish', 'help', '')]
    [string]$Action = '',

    [Parameter(Position=1)]
    [ValidateSet('major', 'minor', 'patch')]
    [string]$BumpType = 'patch',

    [switch]$DryRun
)

$ErrorActionPreference = 'Stop'
$RepoRoot = Split-Path $PSScriptRoot -Parent
$Repository = 'Delphi-DAF/dafce'
. (Join-Path $PSScriptRoot 'release-lib.ps1')

$Changelogs = @((Join-Path $RepoRoot 'CHANGELOG.md'), (Join-Path $RepoRoot 'CHANGELOG.es.md'))

function Show-Help {
    Write-Host ''
    Write-Host "Release de $Repository" -ForegroundColor Cyan
    Write-Host ''
    Write-Host 'Uso: pwsh eng/release.ps1 <prepare [patch|minor|major] | publish | help> [-DryRun]'
    Write-Host ''
    Write-Host '  prepare  En una rama de release: sube src/VERSION.txt, corta CHANGELOG.md y'
    Write-Host '           CHANGELOG.es.md, y crea el commit de release.'
    Write-Host '  publish  Comprueba el sitio, fusiona la rama en main, crea el tag, empuja y crea'
    Write-Host '           la release en GitHub.'
    Write-Host ''
    Write-Host 'Flujo: prepare -DryRun, prepare, revisar git diff HEAD~1, publish -DryRun, publish.'
    Write-Host ''
}

function Invoke-Prepare {
    param([string]$Type)

    Assert-ReleaseBranch
    Assert-CleanWorkingTree
    foreach ($file in $Changelogs) {
        if (-not (Test-Path $file)) {
            throw "Falta $(Split-Path $file -Leaf). El changelog es un par: CHANGELOG.md y CHANGELOG.es.md."
        }
        if (-not (Test-UnreleasedHasContent $file)) {
            throw "No hay ninguna sección con contenido en [Unreleased] de $(Split-Path $file -Leaf). Nada que liberar."
        }
    }

    $currentVersion = Get-CurrentVersion
    $newVersion = Step-Version $currentVersion $Type
    $label = if ($DryRun) { 'Previsualización de release' } else { 'Preparando release' }

    Write-Host ''
    Write-Host "$label ($Repository)..." -ForegroundColor Cyan
    Write-Host "  Rama:            $(Get-CurrentBranch)" -ForegroundColor White
    Write-Host "  Versión actual:  $currentVersion" -ForegroundColor Yellow
    Write-Host "  Nueva versión:   $newVersion" -ForegroundColor Green
    Write-Host ''

    if ($DryRun) {
        Write-DryRun "CHANGELOG.md y CHANGELOG.es.md: [Unreleased] -> [$newVersion] - $(Get-Date -Format 'yyyy-MM-dd'), enlaces contra v$currentVersion"
        Write-DryRun "src/VERSION.txt y la constante Version de MiniSpec: $currentVersion -> $newVersion"
        Write-DryRun "git commit -m '$(Get-ReleaseSubject $newVersion)'"
        Write-Host ''
        Write-Host 'No se ha modificado nada.' -ForegroundColor Green
        Write-Host ''
        return
    }

    Update-Changelog -Files $Changelogs -Version $newVersion -PreviousVersion $currentVersion
    Set-Version $newVersion
    New-ReleaseCommit -Version $newVersion -Files ((Get-VersionFiles) + $Changelogs)

    Write-Host "Release $newVersion preparada." -ForegroundColor Green
    Write-Host ''
    Write-Host '  Revisar:   git diff HEAD~1' -ForegroundColor Yellow
    Write-Host '  Publicar:  pwsh eng/release.ps1 publish' -ForegroundColor Yellow
    Write-Host '  Corregir:  git reset HEAD~1 --soft' -ForegroundColor Yellow
    Write-Host ''
}

# publish-docs corre solo al llegar a main, y main solo se mueve al publicar: lo que rompa el
# sitio en la rama de release aparece con la release ya pública. Aquí corre el mismo job en
# local, sobre el commit que se va a publicar, antes de tocar nada (eng/check-site.py).
function Assert-SiteBuilds {
    if (-not (Get-Command python3 -ErrorAction SilentlyContinue)) {
        throw 'No se encuentra python3, y comprobar el sitio lo necesita. Nada se ha tocado.'
    }
    Write-Host '  Comprobando el sitio: el job build de publish-docs, en local...' -ForegroundColor Cyan
    python3 (Join-Path $PSScriptRoot 'check-site.py') --rev HEAD
    switch ($LASTEXITCODE) {
        0 { return }
        3 { return }  # el job no corre en este repo: no hay sitio que se pueda romper
        default { throw "El sitio no pasa el job de publish-docs (rc=$LASTEXITCODE): en main no se desplegaría. Nada se ha tocado." }
    }
}

if ($Action -eq '' -or $Action -eq 'help') {
    Show-Help
    exit 0
}

Assert-Repository
switch ($Action) {
    'prepare' { Invoke-Prepare -Type $BumpType }
    'publish' { Publish-Release -BeforeMerge { Assert-SiteBuilds } }
}
