{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.Compile;

interface

uses
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Command,
  PasBuild.Utils,
  PasBuild.UpToDate,
  PasBuild.Bootstrap;

type
  { Compile command - builds the executable }
  TCompileCommand = class(TBuildCommand)
  protected
    { True to analyse the sources only (the check goal). }
    function CheckOnly(): Boolean; virtual;
    function GetName: string; override;
    function BuildCompilerCommand(const ASourcePath: string): string;
  public
    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;
  end;

  { Check command - what compile compiles, parsed and analysed only: it
    reports the compiler's errors and warnings and writes no compiled units
    and no executable.  A module's dependencies need not be built. }
  TCheckCommand = class(TCompileCommand)
  protected
    function CheckOnly(): Boolean; override;
    function GetName: string; override;
  public
    { The compiler's warnings in AOutput, each once.  A check that succeeds
      prints them: they are what it was run for, not noise around a build. }
    static function WarningsIn(const AOutput: string): TStringList;
  end;

{ The build stamp of a goal that runs ACommand on the files ASourceNames;
  nil when every build has to compile.  An earlier stamp is then deleted, as
  it is about a result that is being replaced. }
function StampFor(const AStatusDir, ACommand, ASourceNames: string): TBuildStamp;
{ Whether the compilation can be skipped; the log says so or, when AVerbose,
  why not. }
function IsUpToDate(AStamp: TBuildStamp; AVerbose: Boolean): Boolean;
{ Record the compilation that succeeded.  The goal's result: 1 when it was
  up to date and came out different (--verify-up-to-date). }
function FinishStamp(AStamp: TBuildStamp): Int;
{ ACommand with the option that makes the compiler list its inputs. }
function StartStamp(AStamp: TBuildStamp; const ACommand: string): string;

implementation

uses
  StrUtils, IO.Files,
  PasBuild.CLI,
  PasBuild.Command.ProcessResources,
  PasBuild.Compiler.Backend;

procedure AppendFlag(var ACmd: string; const AFlag: string);
begin
  if AFlag <> '' then
    ACmd := ACmd + ' ' + AFlag;
end;

function StampFor(const AStatusDir, ACommand, ASourceNames: string): TBuildStamp;
var
  Compiler: string;
begin
  Result := nil;
  if AStatusDir = '' then
    Exit;
  Result := TBuildStamp.Create(AStatusDir);
  if (not TBuildStamp.SkipUpToDate) or
     (TUtils.GetCompilerBackend().InputListFlag(Result.ListFile) = '') then
  begin
    Result.Forget();
    Exit(nil);
  end;
  Compiler := TUtils.ExecutableOnPath(TUtils.GetCompilerBackend().Executable);
  Result.Describe('the project directory', TUtils.CurrentDir());
  Result.Describe('the version of PasBuild', PASBUILD_VERSION);
  Result.Describe('the compiler', Compiler + #9 + IntToStr(FileSize(Compiler)) +
    #9 + IntToStr(GetModifiedMillis(Compiler)));
  Result.Describe('the command line', ACommand);
  Result.Describe('the set of source files', ASourceNames);
end;

function IsUpToDate(AStamp: TBuildStamp; AVerbose: Boolean): Boolean;
var
  Reason: string;
begin
  Result := False;
  if AStamp = nil then
    Exit;
  if TBuildStamp.Force then
    Reason := '--force'
  else
    Reason := AStamp.ReasonToCompile();
  Result := (Reason = '') and not TBuildStamp.Verify;
  if (Reason = '') and TBuildStamp.Verify then
  begin
    TUtils.LogInfo('Up to date; compiling to verify it');
    AStamp.Expect();
  end
  else if Result then
    TUtils.LogInfo('Up to date, nothing to compile')
  else if AVerbose then
    TUtils.LogInfo('Compiling: ' + Reason);
end;

function StartStamp(AStamp: TBuildStamp; const ACommand: string): string;
begin
  Result := ACommand;
  if AStamp = nil then
    Exit;
  AStamp.Starting();
  AppendFlag(Result, TUtils.GetCompilerBackend().InputListFlag(AStamp.ListFile));
end;

function FinishStamp(AStamp: TBuildStamp): Int;
var
  Different: string;
begin
  Result := 0;
  Different := AStamp.Unexpected();
  AStamp.Finished();
  if Different = '' then
    Exit;
  TUtils.LogError('Found up to date, but compiling gave a different ' + Different);
  AStamp.Forget();
  Result := 1;
end;

{ TCompileCommand }

function TCompileCommand.GetName: string;
begin
  Result := 'compile';
end;

function TCompileCommand.CheckOnly(): Boolean;
begin
  Result := False;
end;

function TCompileCommand.BuildCompilerCommand(const ASourcePath: string): string;
var
  OutputDir, ExeName: string;
  UnitPaths, IncludePaths, ActiveDefines: TStringList;
  UnitPath, IncludePath, Define, Option, ProfileId: string;
  Profile: TProfile;
  ConditionalPath: TConditionalPath;
  BasePath, s: string;
  I: Int;
  Backend: TCompilerBackend;
begin
  Backend := TUtils.GetCompilerBackend();

  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);
  ExeName := Config.BuildConfig.ExecutableName;
  if ExeName <> '' then
    ExeName := ExeName + TUtils.GetPlatformExecutableSuffix();

  Result := Backend.BaseCommand();
  AppendFlag(Result, Backend.SourceFlag(ASourcePath));
  if CheckOnly() then
    AppendFlag(Result, Backend.CheckFlag())
  else
  begin
    AppendFlag(Result, Backend.OutputFlags(OutputDir, ExeName));
    AppendFlag(Result, Backend.UnitOutputDirFlag(
      OutputDir + DirectorySeparator + 'units'));
    AppendFlag(Result, Backend.IncrementalFlag());

    // A library's bootstrap program only exists to compile every unit;
    // linking it would require the system libraries those units import
    if Config.BuildConfig.ProjectType = ptLibrary then
      AppendFlag(Result, Backend.SkipLinkFlag());
  end;

  // Collect all active defines (global + profile)
  ActiveDefines := TStringList.Create();
  try
    ActiveDefines.Duplicates := dupIgnore;
    ActiveDefines.Sorted := True;

    // Add global defines
    ActiveDefines.AddStrings(Config.BuildConfig.Defines);

    // Add profile defines for each active profile (applied in order)
    for ProfileId in ProfileIds do
    begin
      Profile := Config.Profiles.FindById(ProfileId);
      if Assigned(Profile) then
      begin
        TUtils.LogInfo('Activating profile: ' + ProfileId);
        ActiveDefines.AddStrings(Profile.Defines);
      end
      else
      begin
        TUtils.LogWarning('Profile not found: ' + ProfileId);
        TUtils.NoteUnknownProfile(ProfileId, Config.Name);
      end;
    end;

    // Add unit search paths (-Fu)
    BasePath := TUtils.NormalizePath(Config.BuildConfig.SourceDirectory);

    if not Config.BuildConfig.ManualUnitPaths then
      AppendFlag(Result, Backend.UnitPathFlag(BasePath));

    if Config.BuildConfig.ManualUnitPaths then
    begin
      // Manual mode: Only use paths explicitly listed in <unitPaths>
      // Apply conditional filtering to manual paths
      UnitPaths := TStringList.Create();
      try
        UnitPaths.Duplicates := dupIgnore;
        UnitPaths.Sorted := True;

        for I := 0 to Config.BuildConfig.UnitPaths.Count - 1 do
        begin
          ConditionalPath := Config.BuildConfig.UnitPaths[I];
          if TUtils.IsConditionMet(ConditionalPath.Condition, ActiveDefines) then
            UnitPaths.Add(TUtils.NormalizePath(ConditionalPath.Path));
        end;

        for UnitPath in UnitPaths do
          AppendFlag(Result, Backend.UnitPathFlag(UnitPath));
      finally
        UnitPaths.Free();
      end;
    end
    else
    begin
      // Auto-scan mode (default): Scan all directories, apply conditional filtering
      UnitPaths := TUtils.ScanForUnitPathsFiltered(
        BasePath,
        Config.BuildConfig.UnitPaths,
        ActiveDefines
      );

      // If manual paths were listed, add them too.
      // Paths starting with ../ or ./ are relative to the module root (project.xml
      // directory) and must not be prefixed with the source directory. All other
      // paths are resolved relative to the base source directory.
      for I := 0 to Config.BuildConfig.UnitPaths.Count - 1 do
      begin
        ConditionalPath := Config.BuildConfig.UnitPaths[I];
        if TUtils.IsConditionMet(ConditionalPath.Condition, ActiveDefines) then
        begin
          if TUtils.IsModuleRootRelativePath(ConditionalPath.Path) then
            s := TUtils.NormalizePath(ConditionalPath.Path)
          else
            s := TUtils.NormalizePath(BasePath + '/' + ConditionalPath.Path);
          UnitPaths.Add(s);
        end;
      end;

      try
        for UnitPath in UnitPaths do
          AppendFlag(Result, Backend.UnitPathFlag(UnitPath));
      finally
        UnitPaths.Free();
      end;
    end;

    // Add resolved module dependency paths
    for I := 0 to Config.BuildConfig.ResolvedModulePaths.Count - 1 do
    begin
      UnitPath := TUtils.NormalizePath(Config.BuildConfig.ResolvedModulePaths[I]);
      AppendFlag(Result, Backend.UnitPathFlag(UnitPath));
    end;

    // Add module dependency source directories for backends that compile
    // dependencies from source.  They follow the units paths so any cached
    // dependency units are found first.
    if Backend.CompilesDependenciesFromSource() then
      for I := 0 to Config.BuildConfig.ResolvedModuleSourcePaths.Count - 1 do
      begin
        UnitPath := TUtils.NormalizePath(Config.BuildConfig.ResolvedModuleSourcePaths[I]);
        AppendFlag(Result, Backend.UnitPathFlag(UnitPath));
      end;

    // Add include search paths
    // Always add output directory first (for filtered resource includes like version.inc)
    AppendFlag(Result, Backend.IncludePathFlag(OutputDir));

    // Check all unit paths (both base and subdirs) for *.inc files
    IncludePaths := TStringList.Create();
    try
      IncludePaths.Duplicates := dupIgnore;
      IncludePaths.Sorted := True;

      if Config.BuildConfig.ManualUnitPaths then
      begin
        // Manual mode: Check base path + manually listed paths for *.inc files
        // Check base directory
        if TUtils.DirectoryContainsIncludeFiles(BasePath) then
          IncludePaths.Add(BasePath);

        // Check each manually specified unit path
        for I := 0 to Config.BuildConfig.UnitPaths.Count - 1 do
        begin
          ConditionalPath := Config.BuildConfig.UnitPaths[I];
          if TUtils.IsConditionMet(ConditionalPath.Condition, ActiveDefines) then
          begin
            UnitPath := TUtils.NormalizePath(ConditionalPath.Path);
            if TUtils.DirectoryContainsIncludeFiles(UnitPath) then
              IncludePaths.Add(UnitPath);
          end;
        end;
      end
      else
      begin
        // Auto-scan mode: Use full auto-scan with conditional filtering
        IncludePaths.Free();
        // Use IncludePaths if specified, otherwise fall back to UnitPaths
        if Config.BuildConfig.IncludePaths.Count > 0 then
          IncludePaths := TUtils.ScanForIncludePathsFiltered(
            BasePath,
            Config.BuildConfig.IncludePaths,
            ActiveDefines
          )
        else
          IncludePaths := TUtils.ScanForIncludePathsFiltered(
            BasePath,
            Config.BuildConfig.UnitPaths,
            ActiveDefines
          );
      end;

      for IncludePath in IncludePaths do
        AppendFlag(Result, Backend.IncludePathFlag(IncludePath));
    finally
      IncludePaths.Free();
    end;

    // Add global defines
    for Define in Config.BuildConfig.Defines do
      AppendFlag(Result, Backend.DefineFlag(Define));

    // Add global compiler options
    for Option in Config.BuildConfig.CompilerOptions do
      AppendFlag(Result, Backend.ExtraOptionFlag(Option));

    // Add profile-specific defines and compiler options (applied in order)
    for ProfileId in ProfileIds do
    begin
      Profile := Config.Profiles.FindById(ProfileId);
      if Assigned(Profile) then
      begin
        for Define in Profile.Defines do
          AppendFlag(Result, Backend.DefineFlag(Define));
        for Option in Profile.CompilerOptions do
          AppendFlag(Result, Backend.ExtraOptionFlag(Option));
      end;
    end;

  finally
    ActiveDefines.Free();
  end;
end;

function TCompileCommand.Execute: Int;
var
  MainSourcePath, OutputDir, UnitsDir, BootstrapPath, ProfileId: string;
  Command: string;
  ActiveDefines: TStringList;
  Profile: TProfile;
  StatusDir, LogFile: string;
  SourceFiles, IncludeFiles: TStringList;
  Unsupported, Task, Warning, SourceNames: string;
  Stamp: TBuildStamp;
begin
  Result := 0;
  if CheckOnly() then
    Task := 'Check'
  else
    Task := 'Build';

  { A compiler that cannot be started is named, with the ways to provide
    it, before anything else is said about it }
  if not TUtils.GetCompilerBackend().Found then
  begin
    TUtils.LogError(TUtils.CompilerNotFoundError(
      TUtils.GetCompilerBackend().Executable, Config.Name));
    Result := 1;
    Exit;
  end;

  { A project that declares its compilers is not handed to another one:
    the error says so, rather than leaving a wall of compile errors }
  Unsupported := TUtils.CompilerSupportError(Config.Compilers,
    TUtils.DetectCompilerName(), TUtils.DetectCompilerVersion(), Config.Name);
  if Unsupported <> '' then
  begin
    TUtils.LogError(Unsupported);
    Result := 1;
    Exit;
  end;

  if CheckOnly() and (TUtils.GetCompilerBackend().CheckFlag() = '') then
  begin
    TUtils.LogError('The ' + TUtils.GetCompilerBackend().Name() +
      ' compiler cannot check a project without compiling it. Use: pasbuild compile');
    Result := 1;
    Exit;
  end;

  if CheckOnly() then
    TUtils.LogInfo('Checking project...')
  else
    TUtils.LogInfo('Compiling project...');

  // Verify directory layout
  if not TUtils.VerifyDirectoryLayout('.', Config.BuildConfig.SourceDirectory) then
  begin
    Result := 1;
    Exit;
  end;

  // Create output directories first (needed for bootstrap generation)
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);
  UnitsDir := OutputDir + DirectorySeparator + 'units';

  if not ForceDirectories(OutputDir) then
  begin
    TUtils.LogError('Failed to create output directory: ' + OutputDir);
    Result := 1;
    Exit;
  end;

  if not ForceDirectories(UnitsDir) then
  begin
    TUtils.LogError('Failed to create units directory: ' + UnitsDir);
    Result := 1;
    Exit;
  end;

  // For library projects, generate bootstrap program
  if Config.BuildConfig.ProjectType = ptLibrary then
  begin
    BootstrapPath := OutputDir + DirectorySeparator + 'bootstrap_program.pas';

    // Collect active defines (same logic as BuildCompilerCommand)
    ActiveDefines := TStringList.Create();
    try
      ActiveDefines.Duplicates := dupIgnore;
      ActiveDefines.Sorted := True;
      ActiveDefines.AddStrings(Config.BuildConfig.Defines);

      // Add defines from each active profile in order
      for ProfileId in ProfileIds do
      begin
        Profile := Config.Profiles.FindById(ProfileId);
        if Assigned(Profile) then
          ActiveDefines.AddStrings(Profile.Defines);
      end;

      if not TBootstrapGenerator.GenerateBootstrapProgram(Config, BootstrapPath, ActiveDefines) then
      begin
        TUtils.LogError('Failed to generate bootstrap program');
        Result := 1;
        Exit;
      end;
    finally
      ActiveDefines.Free();
    end;

    // Use bootstrap program as main source
    MainSourcePath := BootstrapPath;
  end
  else
  begin
    // Application project: Check if main source file exists
    MainSourcePath := TUtils.NormalizePath(Config.BuildConfig.SourceDirectory + '/' + Config.BuildConfig.MainSource);
    if not FileExists(MainSourcePath) then
    begin
      TUtils.LogError('Main source file not found: ' + MainSourcePath);
      Result := 1;
      Exit;
    end;
  end;

  // Check the configured compiler responds to a version probe.  Report the
  // actual executable (which may be a --compiler override like ppcx64), not a
  // hardcoded 'fpc' — the old message misled users who passed --compiler.
  if not TUtils.IsCompilerAvailable() then
  begin
    TUtils.LogError('Compiler not found or not responding: '
      + TUtils.GetCompilerBackend().Executable);
    TUtils.LogError('Check the path passed to --compiler, or install the '
      + 'compiler and add it to your PATH');
    Result := 1;
    Exit;
  end;

  // Create status directory and collect source information
  try
    StatusDir := TUtils.CreateStatusDirectory(Name);

    // Collect and write source files list
    SourceFiles := TUtils.CollectSourceFiles(TUtils.NormalizePath(Config.BuildConfig.SourceDirectory));
    try
      TUtils.LogInfo('Found ' + IntToStr(SourceFiles.Count) + ' source file(s)');
      TUtils.WriteListFile(StatusDir + DirectorySeparator + 'inputUnits.lst', SourceFiles);
      SourceNames := SourceFiles.Text;
    finally
      SourceFiles.Free();
    end;

    // Collect and write include files list
    IncludeFiles := TUtils.CollectIncludeFiles(TUtils.NormalizePath(Config.BuildConfig.SourceDirectory));
    try
      if IncludeFiles.Count > 0 then
        TUtils.LogInfo('Found ' + IntToStr(IncludeFiles.Count) + ' include file(s)');
      TUtils.WriteListFile(StatusDir + DirectorySeparator + 'inputIncludeFiles.lst', IncludeFiles);
    finally
      IncludeFiles.Free();
    end;

    LogFile := StatusDir + DirectorySeparator + 'compiler.log';
  except
    on E: Exception do
    begin
      TUtils.LogWarning('Failed to create status directory: ' + E.Message);
      // Continue without status tracking
      StatusDir := '';
    end;
  end;

  // Build compiler command
  Command := BuildCompilerCommand(MainSourcePath);

  Stamp := nil;
  if not CheckOnly() then
  begin
    Stamp := StampFor(StatusDir, Command, SourceNames);
    if IsUpToDate(Stamp, FVerbose) then
      Exit;
    Command := StartStamp(Stamp, Command);
  end;

  // Execute FPC (verbose mode shows full output, quiet mode logs to file)
  if FVerbose then
  begin
    // Verbose mode: Show full FPC output to console
    TUtils.LogInfo('Build command: ' + Command);
    WriteLn();
    Result := TUtils.ExecuteProcess(Command, True);
    WriteLn();
    if Result = 0 then
      TUtils.LogInfo(Task + ' successful')
    else
      TUtils.LogError(Task + ' failed with exit code: ' + IntToStr(Result));
  end
  else
  begin
    // Quiet mode: Clean console output, full output logged to file
    if StatusDir <> '' then
    begin
      Result := TUtils.ExecuteProcessWithLog(Command, LogFile, True);
      if CheckOnly() and (Result = 0) then
        for Warning in TCheckCommand.WarningsIn(ReadFile(LogFile)) do
          TUtils.LogWarning(Warning);
      if Result = 0 then
        TUtils.LogInfo(Task + ' successful (see ' + LogFile + ' for details)')
      else
        TUtils.LogError(Task + ' failed with exit code: ' + IntToStr(Result) + ' (see ' + LogFile + ' for details)');
    end
    else
    begin
      // Fallback if status directory creation failed
      TUtils.LogInfo('Build command: ' + Command);
      WriteLn();
      Result := TUtils.ExecuteProcess(Command, True);
      WriteLn();
      if Result = 0 then
        TUtils.LogInfo(Task + ' successful')
      else
        TUtils.LogError(Task + ' failed with exit code: ' + IntToStr(Result));
    end;
  end;

  if (Stamp <> nil) and (Result = 0) then
    Result := FinishStamp(Stamp);
end;

{ TCheckCommand }

function TCheckCommand.CheckOnly(): Boolean;
begin
  Result := True;
end;

static function TCheckCommand.WarningsIn(const AOutput: string): TStringList;
var
  Lines: TStringList;
  Line: string;
begin
  Result := TStringList.Create();
  Lines := TStringList.Create();
  Lines.Text := AOutput;
  for Line in Lines do
    if (Pos('Warning: ', Line) = 0) and (Result.IndexOf(Trim(Line)) < 0) then
      Result.Add(Trim(Line));
end;

function TCheckCommand.GetName: string;
begin
  Result := 'check';
end;

{ TCompileCommand }

function TCompileCommand.GetDependencies: TBuildCommandList;
begin
  Result := TBuildCommandList.Create();
  try
    // compile depends on: process-resources
    Result.Add(TProcessResourcesCommand.Create(Config, Config.ResourcesConfig, Config.BuildConfig.OutputDirectory));
  except
    Result.Free();
    raise;
  end;
end;

end.
