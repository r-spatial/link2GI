.otb_ps_quote <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

# Pass native arguments through ProcessStartInfo rather than interpolating them
# into cmd.exe or relying on PowerShell's version-dependent native quoting.
.otb_windows_script <- function(gili, args, require_env = FALSE) {
  launcher <- gili$launcher
  if (is.null(launcher) || length(launcher) != 1L || is.na(launcher) || !nzchar(launcher)) launcher <- gili$otbCmd
  if (!is.character(launcher) || length(launcher) != 1L || is.na(launcher) || !nzchar(launcher)) {
    stop("OTB launcher not found (gili$launcher).", call. = FALSE)
  }
  env_script <- gili$envScript
  has_env <- !is.null(env_script) && length(env_script) == 1L && !is.na(env_script) && nzchar(env_script)
  if (isTRUE(require_env) && (!has_env || !file.exists(env_script))) {
    stop("runOTB_isolated(): gili$envScript not found. Supply otbenv.ps1 or otbenv.bat.", call. = FALSE)
  }
  lines <- c("$ErrorActionPreference = 'Stop'", "try {", "  $workingDirectory = (Get-Location).Path")
  if (has_env) {
    extension <- tolower(tools::file_ext(env_script))
    if (extension == "ps1") {
      lines <- c(lines, paste0("  . ", .otb_ps_quote(env_script)))
    } else if (extension == "bat") {
      # Import the batch environment inside the child only. A temporary loader
      # captures `set` internally, so environment contents never become run logs.
      bat_path <- gsub("%", "%%", env_script, fixed = TRUE)
      batch <- paste(c("@echo off", "chcp 65001 >nul", paste0('call "', bat_path, '" >nul'),
                       "if errorlevel 1 exit /b %errorlevel%", "set"), collapse = "\r\n")
      lines <- c(lines,
        "  $loader = [IO.Path]::GetTempFileName()",
        "  [IO.File]::Delete($loader)", "  $loader += '.cmd'",
        "  try {",
        paste0("    [IO.File]::WriteAllText($loader, ", .otb_ps_quote(batch), ", (New-Object Text.UTF8Encoding($false)))"),
        "    $envInfo = New-Object Diagnostics.ProcessStartInfo",
        "    $envInfo.FileName = $env:ComSpec",
        "    $envInfo.Arguments = '/d /s /c \"\"' + $loader + '\"\"'",
        "    $envInfo.UseShellExecute = $false", "    $envInfo.CreateNoWindow = $true",
        "    $envInfo.RedirectStandardOutput = $true",
        "    $envInfo.StandardOutputEncoding = New-Object Text.UTF8Encoding($false)",
        "    $envProcess = [Diagnostics.Process]::Start($envInfo)",
        "    $environmentText = $envProcess.StandardOutput.ReadToEnd()",
        "    $envProcess.WaitForExit()",
        "    if ($envProcess.ExitCode -ne 0) { throw ('OTB environment script failed: ' + $envProcess.ExitCode) }",
        "    foreach ($line in [Regex]::Split($environmentText, '\r?\n')) {",
        "      if ($line -match '^([^=]+)=(.*)$') { [Environment]::SetEnvironmentVariable($Matches[1], $Matches[2], 'Process') }",
        "    }", "  } finally { Remove-Item -LiteralPath $loader -Force -ErrorAction SilentlyContinue }")
    } else stop("Unsupported OTB environment script extension: ", extension, call. = FALSE)
  }
  root <- gili$otbRoot
  if (is.null(root)) root <- gili$rootDir
  if (!is.null(root) && length(root) == 1L && !is.na(root) && nzchar(root)) {
    lines <- c(lines, paste0("  $env:PATH = ", .otb_ps_quote(paste(c(file.path(root, "bin"), file.path(root, "lib")), collapse = ";")), " + ';' + $env:PATH"))
    applications <- .otb_application_dirs(root)
    if (length(applications)) lines <- c(lines, paste0("  $env:OTB_APPLICATION_PATH = ", .otb_ps_quote(paste(applications, collapse = ";"))))
    for (name in c("GDAL_DATA", "PROJ_LIB", "PROJ_DATA")) {
      path <- file.path(root, "share", if (name == "GDAL_DATA") "gdal" else "proj")
      if (dir.exists(path)) lines <- c(lines, paste0("  $env:", name, " = ", .otb_ps_quote(path)))
    }
  }
  c(lines,
    "  $info = New-Object Diagnostics.ProcessStartInfo",
    paste0("  $info.FileName = ", .otb_ps_quote(launcher)),
    paste0("  $info.Arguments = ", .otb_ps_quote(paste(shQuote(args, type = "cmd"), collapse = " "))),
    "  $info.UseShellExecute = $false", "  $info.WorkingDirectory = $workingDirectory",
    "  $process = [Diagnostics.Process]::Start($info)", "  $process.WaitForExit()",
    "  exit $process.ExitCode", "} catch {", "  [Console]::Error.WriteLine($_.Exception.Message)", "  exit 1", "}")
}

.otb_process_call <- function(gili, args, require_env = FALSE, preview = FALSE) {
  platform <- gili$platform
  if (is.null(platform)) platform <- .otb_platform()
  if (identical(platform, "Windows")) {
    script <- paste(.otb_windows_script(gili, args, require_env), collapse = "\n")
    encoded <- jsonlite::base64_enc(iconv(enc2utf8(script), from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]])
    encoded <- gsub("[\r\n]", "", encoded)
    return(list(command = "powershell.exe", args = c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-EncodedCommand", encoded), env = NULL))
  }
  launcher <- gili$launcher
  if (isTRUE(preview) && (is.null(launcher) || is.na(launcher) || !nzchar(launcher))) launcher <- gili$otbCmd
  has_root <- any(c("otbRoot", "rootDir", "pathOTB", "binDir") %in% names(gili))
  env <- if (!isTRUE(preview) || has_root) .otb_env_linux(.otb_root_from_gili(gili), platform) else NULL
  list(command = launcher, args = args, env = env)
}
