{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.CLI;

interface

uses
  StrUtils,
  Classes, SysUtils,
  PasBuild.Utils.Console;

const
  PASBUILD_VERSION = {$EMBEDSTR '../../../target/version.inc'};
  PASBUILD_BUILD_DATE = {$EMBEDSTR '../../../target/build-date.inc'};

type
  { Valid build goals }
  TBuildGoal = (bgUnknown, bgClean, bgProcessResources, bgCheck, bgCompile, bgProcessTestResources, bgTestCompile, bgTest, bgPackage, bgSourcePackage, bgInstall, bgDependencyTree, bgResolve, bgInit, bgPublish);

  { Parsed command-line arguments }
  TCommandLineArgs = record
    Goal: TBuildGoal;
    GoalString: string;  // Raw goal string (for plugin resolution when Goal = bgUnknown)
    ProfileIds: TStringList;  // Changed from ProfileId to support multiple profiles
    ProjectFile: string;  // Custom project file path (default: project.xml)
    SelectedModule: string;  // Module name for multi-module builds (empty = all modules)
    ForceAllModules: Boolean;  // True when --all is passed; overrides activeByDefault=false
    CompilerExecutable: string;  // Custom Pascal compiler path (empty = default 'fpc')
    SkipUpToDate: Boolean;  // Do not compile modules that are up to date
    VerifyUpToDate: Boolean;  // Compile modules that are up to date and compare the result
    Force: Boolean;  // Compile modules that are up to date too
    NoIncremental: Boolean;  // Disable incremental compilation (Blaise: --no-incremental; FPC: ignored)
    OfflineMode: Boolean;  // Disable remote dependency fetching
    ForceFetch: Boolean;  // Re-download remote dependencies even if already in local repository
    ArchiveUrl: string;  // Source archive URL for publish goal
    RegistryId: string;  // Target registry id for publish goal
    DryRun: Boolean;  // Generate output without submitting (publish goal)
    Sha256Override: string;  // Explicit archive checksum for publish goal
    ShowHelp: Boolean;
    ShowVersion: Boolean;
    ShowLicense: Boolean;
    Verbose: Boolean;
    ColorMode: TColorMode;  // --color=auto|always|never (default: auto)
    Threads: string;  // -T/--threads: modules built at once (N or xC; '' = project.xml or serial)
    ReactorChild: Boolean;  // Internal: one module of a parallel reactor build, run by the reactor
    ErrorMessage: string;
  end;

  { Command-line argument parser }
  TArgumentParser = class
  private
    static function GoalToString(AGoal: TBuildGoal): string;
  public
    static function GoalFromString(const AGoalStr: string): TBuildGoal;
    static function ParseArguments: TCommandLineArgs;
    { ParseArguments over AArgs (the goal first) instead of the command line. }
    static function ParseArgumentList(AArgs: TStringList): TCommandLineArgs;
    static procedure ShowHelp;
    static procedure ShowVersion;
    { The BSD-3-Clause licence text --license prints. }
    static function LicenseText(): string;
    static procedure ShowLicense;
  end;

implementation

uses
  PasBuild.Utils,
  PasBuild.Reactor.Parallel,
  PasBuild.Plugin;

const
  GoalNames: array[TBuildGoal] of string = (
    'unknown',
    'clean',
    'process-resources',
    'check',
    'compile',
    'process-test-resources',
    'test-compile',
    'test',
    'package',
    'source-package',
    'install',
    'dependency-tree',
    'resolve',
    'init',
    'publish'
  );

{ TArgumentParser }

static function TArgumentParser.GoalFromString(const AGoalStr: string): TBuildGoal;
var
  GoalLower: string;
  G: TBuildGoal;
begin
  GoalLower := LowerCase(AGoalStr);
  for G := Low(TBuildGoal) to High(TBuildGoal) do
    if GoalNames[G] = GoalLower then
      Exit(G);
  Result := bgUnknown;
end;

static function TArgumentParser.GoalToString(AGoal: TBuildGoal): string;
begin
  Result := GoalNames[AGoal];
end;

{ AList replaced by the comma-separated items of AText. }
procedure SetProfileIds(AList: TStringList; const AText: string);
var
  Item: string;
begin
  AList.Clear();
  for Item in SplitChar(AText, Ord(',')) do
    AList.Add(Item);
end;

{ Splits a long option written '--name=value' at its first '='.  Short
  options ('-p') and arguments without '=' come back whole, with AHasValue
  False. }
procedure SplitLongOption(const AArg: string; out AName, AValue: string;
  out AHasValue: Boolean);
var
  P: Int;
begin
  AName := AArg;
  AValue := '';
  AHasValue := False;
  if Copy(AArg, 0, 2) <> '--' then
    Exit;
  P := Pos('=', AArg);
  if P < 0 then
    Exit;
  AName := Copy(AArg, 0, P);
  AValue := Copy(AArg, P + 1, Length(AArg) - P - 1);
  AHasValue := True;
end;

static function TArgumentParser.ParseArguments: TCommandLineArgs;
var
  Args: TStringList;
  I: Int;
begin
  Args := TStringList.Create();
  for I := 1 to ParamCount() do
    Args.Add(ParamStr(I));
  Result := ParseArgumentList(Args);
end;

{ The value of the option at AArgs[AIndex]: AInline when it was written
  '--name=value', else the next argument (advancing AIndex).  False when
  there is none, or it is empty. }
function TakeOptionValue(AArgs: TStringList; var AIndex: Int;
  const AInline: string; AHasInline: Boolean; out AValue: string): Boolean;
begin
  if AHasInline then
    AValue := AInline
  else if AIndex + 1 < AArgs.Count then
  begin
    Inc(AIndex);
    AValue := AArgs[AIndex];
  end
  else
    AValue := '';
  Result := AValue <> '';
end;

static function TArgumentParser.ParseArgumentList(AArgs: TStringList): TCommandLineArgs;
var
  I: Int;
  Arg, Name, InlineValue, Value: string;
  HasInline, CompilerFound: Boolean;
  Mode: TColorMode;
  ThreadCount: Int;
begin
  // Initialize result
  Result.Goal := bgUnknown;
  Result.GoalString := '';
  Result.ProfileIds := TStringList.Create();
  Result.ProjectFile := 'project.xml';  // Default
  Result.SelectedModule := '';  // Default: all modules
  Result.ForceAllModules := False;  // Default: respect activeByDefault
  Result.CompilerExecutable := '';  // Default: use 'fpc' from PATH
  Result.SkipUpToDate := False;
  Result.VerifyUpToDate := False;
  Result.Force := False;
  Result.NoIncremental := False;  // Default: let the compiler use its own default
  Result.OfflineMode := False;  // Default: allow remote fetching
  Result.ForceFetch := False;  // Default: use cached dependencies
  Result.ArchiveUrl := '';  // Default: no archive URL
  Result.RegistryId := '';  // Default: use central registry
  Result.DryRun := False;  // Default: submit to registry
  Result.Sha256Override := '';  // Default: download the archive and hash it
  Result.ShowHelp := False;
  Result.ShowVersion := False;
  Result.ShowLicense := False;
  Result.Verbose := False;
  Result.ColorMode := cmAuto;
  Result.Threads := '';  // Default: <threads> in project.xml, else serial
  Result.ReactorChild := False;
  Result.ErrorMessage := '';

  // Pre-pass: extract --compiler (or deprecated --fpc) and --color from
  // anywhere in args, so they apply even when help, or an error about an
  // earlier option, is all that runs.  A bad --color value is reported by
  // the main pass.
  CompilerFound := False;
  I := 0;
  while I < AArgs.Count do
  begin
    SplitLongOption(AArgs[I], Name, InlineValue, HasInline);
    if (Name = '--compiler') and not CompilerFound then
    begin
      if TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
        Result.CompilerExecutable := Value;
      CompilerFound := True;
    end
    else if (Name = '--fpc') and not CompilerFound and (Result.CompilerExecutable = '') then
    begin
      if TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
        Result.CompilerExecutable := Value;
    end
    else if Name = '--color' then
    begin
      if TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) and
        ColorModeFromString(Value, Mode) then
        Result.ColorMode := Mode;
    end;
    Inc(I);
  end;

  // No arguments provided
  if AArgs.Count = 0 then
  begin
    Result.ErrorMessage := 'No goal specified';
    Result.ShowHelp := True;
    Exit;
  end;

  // Handle flags that are not build goals
  Arg := LowerCase(AArgs[0]);
  if (Arg = '--help') or (Arg = '-h') then
  begin
    Result.ShowHelp := True;
    Exit;
  end;
  if Arg = '--version' then
  begin
    Result.ShowVersion := True;
    Exit;
  end;
  if Arg = '--license' then
  begin
    Result.ShowLicense := True;
    Exit;
  end;

  // First parameter is the goal
  Result.Goal := GoalFromString(AArgs[0]);

  // If not a built-in goal, store the raw string for plugin resolution
  if Result.Goal = bgUnknown then
    Result.GoalString := AArgs[0];

  // Parse remaining arguments.  A long option that takes a value accepts it
  // as the next argument or after '=' (--profile release, --profile=release).
  I := 1;
  while I < AArgs.Count do
  begin
    SplitLongOption(AArgs[I], Name, InlineValue, HasInline);

    // Options that take a value
    if (Name = '-p') or (Name = '--profile') then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a profile ID';
        Exit;
      end;
      // Parse comma-separated profile IDs (e.g., -p debug,logging)
      SetProfileIds(Result.ProfileIds, Value);
    end
    // Project file
    else if (Name = '-f') or (Name = '--file') then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a file path';
        Exit;
      end;
      Result.ProjectFile := Value;
    end
    // Module selection (for multi-module builds)
    else if (Name = '-m') or (Name = '--module') then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a module name';
        Exit;
      end;
      Result.SelectedModule := Value;
    end
    // Modules built at once in a multi-module build (Maven's -T)
    else if (Name = '-T') or (Name = '--threads') then
    begin
      if not (TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) and
        ParseThreadSpec(Value, 1, ThreadCount)) then
      begin
        Result.ErrorMessage := 'Option -T/--threads requires a whole number (4) or a multiple of the CPU cores (0.5C)';
        Exit;
      end;
      Result.Threads := Value;
    end
    // Source archive URL for publish goal
    else if Name = '--archive-url' then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a URL';
        Exit;
      end;
      Result.ArchiveUrl := Value;
    end
    // Target registry for publish goal
    else if Name = '--registry' then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a registry id';
        Exit;
      end;
      Result.RegistryId := Value;
    end
    // Explicit archive checksum for publish goal (skips download-and-hash)
    else if Name = '--sha256' then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a 64-character hex checksum';
        Exit;
      end;
      Result.Sha256Override := Value;
    end
    // Compiler executable
    else if Name = '--compiler' then
    begin
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a path to a Pascal compiler executable';
        Exit;
      end;
      Result.CompilerExecutable := Value;
    end
    // Colour mode
    else if Name = '--color' then
    begin
      if not (TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) and
        ColorModeFromString(Value, Mode)) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires auto, always or never';
        Exit;
      end;
      Result.ColorMode := Mode;
    end
    // Deprecated alias
    else if Name = '--fpc' then
    begin
      TUtils.LogWarning('--fpc is deprecated; use --compiler instead');
      if not TakeOptionValue(AArgs, I, InlineValue, HasInline, Value) then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' requires a path to the compiler executable';
        Exit;
      end;
      Result.CompilerExecutable := Value;
    end
    // Flags: a value after '=' is a mistake, not something to ignore
    else if (Name = '-v') or (Name = '--verbose') or (Name = '--all') or
      (Name = '--no-incremental') or (Name = '--offline') or
      (Name = '--force-fetch') or (Name = '--dry-run') or
      (Name = '--skip-up-to-date') or (Name = '--force') or
      (Name = '--verify-up-to-date') or
      (Name = '--reactor-child') then
    begin
      if HasInline then
      begin
        Result.ErrorMessage := 'Option ' + Name + ' takes no value';
        Exit;
      end;
      if (Name = '-v') or (Name = '--verbose') then
        Result.Verbose := True
      else if Name = '--all' then
        Result.ForceAllModules := True  // overrides activeByDefault=false
      else if Name = '--no-incremental' then
        Result.NoIncremental := True  // compiler-specific; ignored by FPC
      else if Name = '--skip-up-to-date' then
        Result.SkipUpToDate := True
      else if Name = '--verify-up-to-date' then
        Result.VerifyUpToDate := True
      else if Name = '--force' then
        Result.Force := True
      else if Name = '--offline' then
        Result.OfflineMode := True
      else if Name = '--force-fetch' then
        Result.ForceFetch := True
      else if Name = '--reactor-child' then
        Result.ReactorChild := True  // internal: run by a parallel reactor build
      else
        Result.DryRun := True;
    end
    else
    begin
      Result.ErrorMessage := 'Unknown option: ' + Name;
      Exit;
    end;

    Inc(I);
  end;
end;

static procedure TArgumentParser.ShowHelp;
var
  Plugins: TStringList;
  I: Int;
begin
  WriteLn('Usage: pasbuild <goal> [options]');
  WriteLn();
  WriteLn('Goals:');
  WriteLn('  clean                   Delete all build artifacts');
  WriteLn('  process-resources       Copy resources to target directory');
  WriteLn('  check                   Report errors and warnings without building (Blaise only; runs: process-resources -> check)');
  WriteLn('  compile                 Build the executable (runs: process-resources -> compile)');
  WriteLn('  process-test-resources  Copy test resources to target directory');
  WriteLn('  test-compile            Compile tests (runs: compile -> process-test-resources -> test-compile)');
  WriteLn('  test                    Run tests (runs: compile -> process-test-resources -> test-compile -> test)');
  WriteLn('  package                 Create release archive (runs: clean -> compile -> package)');
  WriteLn('  source-package          Create source archive with src/, docs, and configured files');
  WriteLn('  install                 Install compiled units to local repository (~/.pasbuild/repository/)');
  WriteLn('  dependency-tree         Show project dependency tree (no compilation)');
  WriteLn('  resolve                 Output resolved build configuration as JSON (no compilation)');
  WriteLn('  init                    Create new project structure');
  WriteLn('  publish                 Publish package to registry');

  // List discovered plugins
  Plugins := TPluginDiscovery.DiscoverAllPlugins();
  try
    if Plugins.Count > 0 then
    begin
      WriteLn();
      WriteLn('Plugins (external):');
      for I := 0 to Plugins.Count - 1 do
        WriteLn('  ', Plugins[I]);
    end;
  finally
    Plugins.Free();
  end;

  WriteLn();
  WriteLn('Options:');
  WriteLn('  -p <profile[,profile...]>    Activate build profile(s)');
  WriteLn('  --profile <id>               Activate build profile (same as -p)');
  WriteLn('  -m <module>, --module        Build specific module in multi-module project');
  WriteLn('  --all                        Build all modules, including those with activeByDefault=false');
  WriteLn('  -T <N|xC>, --threads         Build N modules at once, or x per CPU core (0.5C); overrides <threads>');
  WriteLn('  --skip-up-to-date            Do not compile modules in which nothing changed (Blaise only; experimental)');
  WriteLn('  --force                      With --skip-up-to-date, compile every module');
  WriteLn('  --verify-up-to-date          Compile every module, and fail if one that was up to date comes out different');
  WriteLn('  --no-incremental             Disable incremental compilation (Blaise only; ignored by FPC)');
  WriteLn('  -f <file>, --file <file>     Use alternate project file (default: project.xml)');
  WriteLn('  --compiler <path>            Use custom Pascal compiler (default: fpc)');
  WriteLn('  --fpc <path>                 Deprecated alias for --compiler');
  WriteLn('  --offline                    Disable remote dependency fetching');
  WriteLn('  --force-fetch                Re-download remote dependencies even if cached');
  WriteLn('  --archive-url <url>          Source archive URL for publish goal');
  WriteLn('  --registry <id>              Target registry for publish goal (default: central)');
  WriteLn('  --dry-run                    Generate output without submitting (publish goal)');
  WriteLn('  --sha256 <hex>               Archive checksum for publish goal (skips download)');
  WriteLn('  -v, --verbose                Show full compiler output');
  WriteLn('  --color <auto|always|never>  Colour the output (default: auto, a terminal without NO_COLOR)');
  WriteLn('  -h, --help                   Show this help message');
  WriteLn('  --version                    Show version information');
  WriteLn('  --license                    Show license information');
  WriteLn();
  WriteLn('A long option that takes a value also accepts it after "=":');
  WriteLn('--profile=release is the same as --profile release.');
  WriteLn();
  WriteLn('Examples:');
  WriteLn('  pasbuild check                        # Find errors without building');
  WriteLn('  pasbuild compile                      # Build with default settings');
  WriteLn('  pasbuild compile -p debug             # Build with debug profile');
  WriteLn('  pasbuild compile -p release           # Build with release profile');
  WriteLn('  pasbuild compile -p base,debug        # Build with base + debug profiles');
  WriteLn('  pasbuild compile -v                   # Build with verbose FPC output');
  WriteLn('  pasbuild compile -f custom.xml        # Use alternate project file');
  WriteLn('  pasbuild compile -f ../../project.xml  # Build from a subdirectory');
  WriteLn('  pasbuild compile -m mymodule          # Build specific module (multi-module)');
  WriteLn('  pasbuild compile --all                # Build all modules (including inactive)');
  WriteLn('  pasbuild compile -T 0.5C              # Build modules in parallel, half the CPU cores');
  WriteLn('  pasbuild dependency-tree              # Show full project dependency tree');
  WriteLn('  pasbuild dependency-tree -m mymodule  # Show dependencies for one module');
  WriteLn('  pasbuild resolve -p unix,debug        # Output resolved build config as JSON');
  WriteLn('  pasbuild resolve -m mymodule          # Resolve specific module only');
  WriteLn('  pasbuild compile --compiler /opt/fpc-3.3.1/bin/fpc  # Use custom FPC');
  WriteLn('  pasbuild compile --compiler releases/v0.3.0/blaise  # Use Blaise compiler');
  WriteLn('  pasbuild test                         # Run tests');
  WriteLn('  pasbuild package                      # Create release archive');
  WriteLn('  pasbuild init                         # Create new project');
  WriteLn();
end;

static procedure TArgumentParser.ShowVersion;
begin
  WriteLn('PasBuild version ', PASBUILD_VERSION);
  WriteLn('Build automation tool for Pascal projects');
  WriteLn('Built: ', PASBUILD_BUILD_DATE);
  WriteLn('Author: Graeme Geldenhuys');
  WriteLn();

  // Show which compiler is being used and its version
  WriteLn('Compiler backend : ', TUtils.GetCompilerBackend().Name());
  WriteLn('Compiler path    : ', TUtils.GetCompilerBackend().Executable);
  WriteLn('Compiler version : ', TUtils.DetectCompilerVersion());
  WriteLn();
end;

static function TArgumentParser.LicenseText(): string;
begin
  Result := '''
    BSD 3-Clause License

    Copyright (c) 2025-2026 by Graeme Geldenhuys

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions are met:

    1. Redistributions of source code must retain the above copyright notice, this
       list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright notice,
       this list of conditions and the following disclaimer in the documentation
       and/or other materials provided with the distribution.

    3. Neither the name of the copyright holder nor the names of its
       contributors may be used to endorse or promote products derived from
       this software without specific prior written permission.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
    AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
    IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
    DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
    FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
    DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
    SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
    OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
    OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
    ''';
end;

static procedure TArgumentParser.ShowLicense;
begin
  WriteLn(LicenseText());
  WriteLn();
end;

end.
