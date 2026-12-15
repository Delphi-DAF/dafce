<#
Lo que comparten el script de release de este repositorio y los de los repositorios que lo heredan.
No se ejecuta solo: lo carga un script de release con `. (Join-Path $PSScriptRoot 'release-lib.ps1')`,
después de definir $RepoRoot (la raíz del repo), $Repository (owner/name de su origin en GitHub) y
$DryRun.

Un repositorio que hereda este por merge recibe también su script de release. Por eso cada script
comprueba con Assert-Repository que publica el repositorio para el que se escribió: el heredado se
niega, y cada repo publica con el suyo.
#>

$DefaultBranch = 'main'

function Write-DryRun {
    param([string]$Message)
    Write-Host "  [dry-run] $Message" -ForegroundColor DarkYellow
}

# git es un comando nativo: su código de salida no dispara $ErrorActionPreference, así que
# un commit que rechaza el hook o un merge con conflictos seguirían adelante sin esto.
function Invoke-Git {
    git -C $RepoRoot @args
    if ($LASTEXITCODE -ne 0) {
        throw "git $($args -join ' ') falló (rc=$LASTEXITCODE)."
    }
}

function Get-CurrentBranch {
    return (git -C $RepoRoot rev-parse --abbrev-ref HEAD).Trim()
}

function Assert-CleanWorkingTree {
    $status = git -C $RepoRoot status --porcelain
    if ($status) {
        throw "El working tree no está limpio. Haz commit o stash de tus cambios primero."
    }
}

function Assert-ReleaseBranch {
    if ((Get-CurrentBranch) -eq $DefaultBranch) {
        throw "No se prepara ni se publica una release desde '$DefaultBranch': usa una rama de release."
    }
}

# owner/name del origin cuando está en GitHub; $null si no.
function Get-OriginRepository {
    $url = git -C $RepoRoot remote get-url origin 2>$null
    if ($LASTEXITCODE -ne 0 -or -not $url) {
        return $null
    }
    if ("$url".Trim() -match 'github\.com[:/]([^/]+/[^/]+?)(\.git)?/?$') {
        return $Matches[1]
    }
    return $null
}

# -ne compara sin distinguir mayúsculas, como GitHub los nombres de repositorio.
function Assert-Repository {
    $origin = Get-OriginRepository
    if (-not $origin -or $origin -ne $Repository) {
        throw "Este script publica $Repository, y el origin de este repo es '$origin': usa el script de release de este repo. Nada se ha tocado."
    }
}

function Get-VersionFile {
    return Join-Path $RepoRoot 'src/VERSION.txt'
}

function Get-CurrentVersion {
    $file = Get-VersionFile
    if (-not (Test-Path $file)) {
        throw "No se encontró el archivo VERSION.txt en $file"
    }
    $version = (Get-Content $file -Raw).Trim()
    if ($version -notmatch '^\d+\.\d+\.\d+$') {
        throw "Formato de versión inválido: $version. Se espera X.Y.Z"
    }
    return $version
}

# Lo que dice el banner de MiniSpec. Es una constante del fuente porque un ejecutable de specs no
# lleva VERSION.txt consigo, así que la escribe quien escribe VERSION.txt.
function Get-MiniSpecVersionFile {
    return Join-Path $RepoRoot 'src/MiniSpec/Daf.MiniSpec.pas'
}

# Lo que Set-Version escribe, y por tanto lo que entra en el commit de release.
function Get-VersionFiles {
    return @((Get-VersionFile), (Get-MiniSpecVersionFile))
}

function Set-Version {
    param([string]$Version)
    # La constante se busca antes de escribir nada: una sustitución que no la encuentra dejaría el
    # banner en la versión anterior sin avisar, y con VERSION.txt ya cambiado.
    $file = Get-MiniSpecVersionFile
    $text = [IO.File]::ReadAllText($file)
    $pattern = "(const Version = ')\d+\.\d+\.\d+(';)"
    if (-not [regex]::IsMatch($text, $pattern)) {
        throw "No se encontró const Version = 'X.Y.Z' en ${file}: el banner de MiniSpec no tendría la versión."
    }
    $Version | Set-Content (Get-VersionFile) -NoNewline
    $text = [regex]::Replace($text, $pattern, "`${1}$Version`${2}")
    [IO.File]::WriteAllText($file, $text, [Text.UTF8Encoding]::new($true))
}

function Step-Version {
    param([string]$Version, [string]$Type)
    $parts = $Version.Split('.')
    $major = [int]$parts[0]
    $minor = [int]$parts[1]
    $patch = [int]$parts[2]
    switch ($Type) {
        'major' { $major++; $minor = 0; $patch = 0 }
        'minor' { $minor++; $patch = 0 }
        'patch' { $patch++ }
    }
    return "$major.$minor.$patch"
}

# El asunto pasa el commit-msg de los repos, y la publicación lo exige como último commit.
function Get-ReleaseSubject {
    param([string]$Version)
    return "chore: release $Version"
}

# El «### en cualquier parte de [Unreleased]» no es laxitud: la sección puede abrir con un
# párrafo --el que apunta a la guía de migración--, y exigir el ### pegado a la cabecera daba
# «Nada que liberar» con 95 entradas debajo. El (?:(?!\n## \[).)*? acota la búsqueda A la
# sección: con un .*? suelto, el ### de la versión anterior valía y un [Unreleased] vacío pasaba.
function Test-UnreleasedHasContent {
    param([string]$File)
    $content = Get-Content $File -Raw
    return $content -match '(?s)## \[Unreleased\](?:(?!\n## \[).)*?\n### \w+'
}

# La versión contra la que compara el enlace de [Unreleased]: la última publicada del changelog.
function Get-UnreleasedBase {
    param([string]$File)
    $content = Get-Content $File -Raw
    if ($content -notmatch '\[Unreleased\]: https://github\.com/[^/]+/[^/]+/compare/v([\d.]+)\.\.\.HEAD') {
        throw "$(Split-Path $File -Leaf) no tiene el enlace de [Unreleased] contra una versión."
    }
    return $Matches[1]
}

# Corta un changelog: [Unreleased] pasa a [Version] con la fecha de hoy, queda un [Unreleased]
# vacío encima, y los enlaces de comparación se mueven. Cada par EN/ES se corta junto: si un
# idioma recibe la versión y el otro se queda con [Unreleased], la divergencia nace en el corte.
function Update-Changelog {
    param([string[]]$Files, [string]$Version, [string]$PreviousVersion)

    $date = Get-Date -Format 'yyyy-MM-dd'
    $base = [regex]::Escape("https://github.com/$Repository/compare")

    # Primero se calculan todos y después se escriben: un fallo en el segundo no deja el primero
    # cortado y el otro sin cortar.
    $cut = @()
    foreach ($file in $Files) {
        $name = Split-Path $file -Leaf
        if (-not (Test-Path $file)) {
            throw "Falta $name."
        }

        # WriteAllText y no Set-Content: Set-Content sin -Encoding escribe ANSI en
        # PowerShell 5.1 y UTF-8 sin BOM en 7, así que se lleva los acentos o el BOM.
        # El BOM que tenga el fichero se conserva.
        $bytes = [System.IO.File]::ReadAllBytes($file)
        $hasBom = $bytes.Length -ge 3 -and $bytes[0] -eq 0xEF -and $bytes[1] -eq 0xBB -and $bytes[2] -eq 0xBF
        $content = Get-Content $file -Raw
        $eol = if ($content -match "`r`n") { "`r`n" } else { "`n" }
        $hadFinalNewline = $content -match '\r?\n\z'

        $content = $content -replace '## \[Unreleased\]', "## [Unreleased]$eol$eol## [$Version] - $date"

        $unreleasedLink = "[Unreleased]: https://github.com/$Repository/compare/v$Version...HEAD"
        $content = $content -replace `
            '\[Unreleased\]: https://github\.com/[^/]+/[^/]+/compare/v[\d.]+\.\.\.HEAD', $unreleasedLink
        # Sin enlace de [Unreleased] la versión nueva quedaría sin el suyo, y nada lo diría.
        if (-not $content.Contains($unreleasedLink)) {
            throw "$name no tiene el enlace de [Unreleased]: no se corta a medias."
        }
        $newLink = "[$Version]: https://github.com/$Repository/compare/v$PreviousVersion...v$Version"
        $content = $content -replace "(\[Unreleased\]: $base/v$([regex]::Escape($Version))\.\.\.HEAD)", "`$1$eol$newLink"

        $content = $content.TrimEnd()
        if ($hadFinalNewline) { $content += $eol }

        $cut += , @($file, $content, $hasBom)
    }
    foreach ($entry in $cut) {
        $enc = New-Object System.Text.UTF8Encoding($entry[2])
        [System.IO.File]::WriteAllText($entry[0], $entry[1], $enc)
    }
}

# Crea el commit de release con Files; si el commit falla, deja Files como en HEAD, que era el
# estado de partida porque el árbol estaba limpio.
function New-ReleaseCommit {
    param([string]$Version, [string[]]$Files)
    try {
        Invoke-Git add @Files
        Invoke-Git commit -m (Get-ReleaseSubject $Version)
    }
    catch {
        git -C $RepoRoot restore --source=HEAD --staged --worktree @Files
        throw "No se creó el commit de release: $($_.Exception.Message) Los ficheros quedan como estaban."
    }
}

# La release la crea gh con la sesión de quien publica. Se comprueba antes del merge:
# después del push, un fallo de acceso deja el tag publicado y la release sin crear.
# Un repo privado sin acceso contesta 404, no 403, así que «no existe» y «no puedo
# verlo» se leen igual.
function Assert-GitHubAccess {
    if (-not (Get-Command gh -ErrorAction SilentlyContinue)) {
        throw "No se encuentra gh. Publicar crea la release con gh: instálalo y ejecuta 'gh auth login'."
    }
    $push = (gh api "repos/$Repository" --jq .permissions.push 2>$null)
    if ($LASTEXITCODE -ne 0 -or "$push".Trim() -ne 'true') {
        throw "gh no tiene permiso de push en $Repository (o no ve el repo). Nada se ha tocado."
    }
}

function Test-ReleaseExists {
    param([string]$Tag)
    gh release view $Tag -R $Repository --json tagName *> $null
    return ($LASTEXITCODE -eq 0)
}

# Publica la release que el último commit prepara: merge a main, tag, push y release en GitHub.
# BeforeMerge corre después de las comprobaciones de acceso y antes de tocar nada, también con
# -DryRun; un repo que no tiene nada que comprobar no lo pasa.
function Publish-Release {
    param([scriptblock]$BeforeMerge)

    Assert-ReleaseBranch
    Assert-CleanWorkingTree
    $currentBranch = Get-CurrentBranch

    $version = Get-CurrentVersion
    $tag = "v$version"
    $releaseSubject = Get-ReleaseSubject $version
    $lastCommitMsg = (git -C $RepoRoot log -1 --format='%s').Trim()
    if ($lastCommitMsg -ne $releaseSubject) {
        throw "El último commit no es '$releaseSubject' (es '$lastCommitMsg'): prepara antes la release."
    }

    # Antes de la simulación, para que -DryRun también conteste si se podrá crear la release.
    Assert-GitHubAccess
    if (Test-ReleaseExists $tag) {
        Write-Host "La release $tag ya existe en $Repository. Nada que publicar." -ForegroundColor Yellow
        return
    }
    if ($BeforeMerge) {
        & $BeforeMerge
    }

    $label = if ($DryRun) { 'Previsualización de publicación' } else { 'Publicando release' }
    Write-Host ''
    Write-Host "$label $tag ($Repository)..." -ForegroundColor Cyan
    Write-Host "  Rama:    $currentBranch -> $DefaultBranch" -ForegroundColor White
    Write-Host "  Versión: $version" -ForegroundColor White
    Write-Host "  gh:      push en $Repository, release $tag aún no existe" -ForegroundColor White
    Write-Host ''

    if ($DryRun) {
        Write-DryRun "git checkout $DefaultBranch"
        Write-DryRun "git pull origin $DefaultBranch"
        Write-DryRun "git merge $currentBranch --no-ff -m 'Merge branch ''$currentBranch'' for release $version'"
        Write-DryRun "git tag -a $tag -m 'Release $version'"
        Write-DryRun "git push origin $DefaultBranch"
        Write-DryRun "git push origin $tag"
        Write-DryRun "gh release create $tag -R $Repository --verify-tag --generate-notes"
        Write-DryRun "git checkout $currentBranch"
        Write-Host ''
        Write-Host 'No se ha modificado nada.' -ForegroundColor Green
        Write-Host ''
        return
    }

    $title = "Release $version"
    $notes = "## Release $version`n`nVer el [CHANGELOG](https://github.com/$Repository/blob/main/CHANGELOG.md) para más detalles."

    # Pase lo que pase a partir de aquí, se vuelve a la rama de partida: si no, un fallo a
    # mitad deja el árbol en main, y lo siguiente que se haga cae allí.
    try {
        Write-Host "  Mergeando $currentBranch -> $DefaultBranch..." -ForegroundColor Cyan
        Invoke-Git checkout $DefaultBranch
        Invoke-Git pull origin $DefaultBranch
        Invoke-Git merge $currentBranch --no-ff -m "Merge branch '$currentBranch' for release $version"

        Write-Host "  Creando tag $tag..." -ForegroundColor Cyan
        Invoke-Git tag -a $tag -m "Release $version"

        Write-Host "  Pusheando $DefaultBranch y tag $tag..." -ForegroundColor Cyan
        Invoke-Git push origin $DefaultBranch
        Invoke-Git push origin $tag

        # --verify-tag: la release se cuelga del tag ya empujado, nunca de uno que gh
        # crearía por su cuenta.
        Write-Host '  Creando release en GitHub...' -ForegroundColor Cyan
        $url = gh release create $tag -R $Repository --verify-tag --title $title --notes $notes --generate-notes
        if ($LASTEXITCODE -ne 0) {
            Write-Host 'Error al crear la release en GitHub. El merge y el tag ya se han pusheado.' -ForegroundColor Red
            Write-Host "Para terminarla: gh release create $tag -R $Repository --verify-tag --title '$title' --generate-notes" -ForegroundColor Yellow
            throw "gh release create falló (rc=$LASTEXITCODE)."
        }
        Write-Host ''
        Write-Host "Release $tag publicada." -ForegroundColor Green
        Write-Host "URL: $url" -ForegroundColor Cyan
    }
    finally {
        # Sin Invoke-Git: si esto falla --un merge con conflictos sigue abierto--, el error que
        # importa es el de arriba, no este.
        if ((Get-CurrentBranch) -ne $currentBranch) {
            Write-Host ''
            Write-Host "  Volviendo a rama $currentBranch..." -ForegroundColor Cyan
            git -C $RepoRoot checkout $currentBranch
            if ($LASTEXITCODE -ne 0) {
                Write-Host "No se pudo volver a ${currentBranch}: el árbol sigue en $(Get-CurrentBranch)." -ForegroundColor Red
            }
        }
    }

    Write-Host ''
    Write-Host 'Publicación completada.' -ForegroundColor Green
    Write-Host ''
}
