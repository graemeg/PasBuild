{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Plugin;

interface

uses
  Classes, SysUtils, StrUtils,
  PasBuild.Types,
  PasBuild.CLI,
  PasBuild.Command;

type
  { Result of querying a plugin for its phase }
  TPluginPhaseInfo = record
    Valid: Boolean;
    AfterGoal: TBuildGoal;
    Description: string;
  end;

  { Discovers and queries external plugins }
  TPluginDiscovery = class
  public
    { Search for a plugin executable named pasbuild-<AGoalName>.
      Search order: <project-dir>/plugins/ -> ~/.pasbuild/plugins/ -> PATH.
      Returns full path or empty string if not found. }
    static function DiscoverPlugin(const AGoalName: string): string;

    { Scan all plugin locations and return deduplicated list of goal names. }
    static function DiscoverAllPlugins: TStringList;

    { Run <AExecutablePath> --pasbuild-phase and parse the response. }
    static function QueryPluginPhase(const AExecutablePath: string): TPluginPhaseInfo;
  private
    static procedure ScanDirectory(const ADir: string; AList: TStringList);
    static function FindExecutable(const ADir, AName: string): string;
  end;

  { Command wrapper for external plugin execution }
  TPluginCommand = class(TBuildCommand)
  private
    FExecutablePath: string;
    FGoalName: string;
    FAfterGoal: TBuildGoal;
    FRegistry: TModuleRegistry;
  protected
    function GetName: string; override;
  public
    constructor Create(AConfig: TProjectConfig; AProfileIds: TStringList;
      const AExecutablePath, AGoalName: string; AAfterGoal: TBuildGoal;
      ARegistry: TModuleRegistry = nil);
    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;
  end;

implementation

uses

  PasBuild.Utils,
  PasBuild.Command.Clean,
  PasBuild.Command.ProcessResources,
  PasBuild.Command.Compile,
  PasBuild.Command.ProcessTestResources,
  PasBuild.Command.Test,
  PasBuild.Command.Package,
  PasBuild.Command.SourcePackage,
  PasBuild.Command.Install,
  PasBuild.Command.Reactor;

const
  PluginPrefix = 'pasbuild-';

{ TPluginDiscovery }

static function TPluginDiscovery.FindExecutable(const ADir, AName: string): string;
var
  FullPath: string;
begin
  Result := '';
  if not DirectoryExists(ADir) then
    Exit;

  // Check with platform suffix (.exe on Windows)
  FullPath := IncludeTrailingPathDelimiter(ADir) + AName + TUtils.GetPlatformExecutableSuffix();
  if FileExists(FullPath) then
  begin
    Result := FullPath;
    Exit;
  end;

  {$IFDEF UNIX}
  // On Unix, also check without suffix (shell scripts)
  FullPath := IncludeTrailingPathDelimiter(ADir) + AName;
  if FileExists(FullPath) then
    Result := FullPath;
  {$ENDIF}
end;

static function TPluginDiscovery.DiscoverPlugin(const AGoalName: string): string;
var
  ExeName: string;
  UserPluginDir: string;
begin
  ExeName := PluginPrefix + AGoalName;

  // 1. Project-local plugins directory
  Result := FindExecutable(TUtils.CurrentDir() + DirectorySeparator + 'plugins', ExeName);
  if Result <> '' then
    Exit;

  // 2. User-global plugins directory
  UserPluginDir := GetUserDir() + '.pasbuild'
    + DirectorySeparator + 'plugins';
  Result := FindExecutable(UserPluginDir, ExeName);
  if Result <> '' then
    Exit;

  // 3. Search PATH
  Result := TUtils.SearchPath(ExeName, GetEnvironmentVariable('PATH'));
end;

static procedure TPluginDiscovery.ScanDirectory(const ADir: string; AList: TStringList);
var
  Names: TStringList;
  Name, Suffix: string;
  I: Int;
begin
  if not DirectoryExists(ADir) then
    Exit;

  Suffix := TUtils.GetPlatformExecutableSuffix();
  Names := TUtils.ListNames(ADir, False);
  for I := 0 to Names.Count - 1 do
  begin
    Name := Names[I];
    if not StartsStr(PluginPrefix, Name) then
      Continue;
    // Strip the pasbuild- prefix
    Name := Copy(Name, Length(PluginPrefix), Length(Name) - Length(PluginPrefix));
    // Strip the .exe suffix on Windows
    if (Suffix <> '') and (Length(Name) > Length(Suffix)) and EndsText(Suffix, Name) then
      Name := Copy(Name, 0, Length(Name) - Length(Suffix));
    if Name <> '' then
      AList.Add(Name);
  end;
end;

static function TPluginDiscovery.DiscoverAllPlugins: TStringList;
var
  UserPluginDir: string;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;

  // Scan project-local plugins
  ScanDirectory(TUtils.CurrentDir() + DirectorySeparator + 'plugins', Result);

  // Scan user-global plugins
  UserPluginDir := GetUserDir() + '.pasbuild'
    + DirectorySeparator + 'plugins';
  ScanDirectory(UserPluginDir, Result);

  // Note: We don't scan entire PATH — that would be expensive.
  // PATH plugins are discoverable by name but not listed in --help.
end;

static function TPluginDiscovery.QueryPluginPhase(const AExecutablePath: string): TPluginPhaseInfo;
var
  Output: string;
  ExitCode: Int;
  PhaseLine: string;
begin
  Result.Valid := False;
  Result.AfterGoal := bgUnknown;
  Result.Description := '';

  ExitCode := TUtils.ExecuteProcessWithCapture(
    TUtils.QuotePath(AExecutablePath) + ' --pasbuild-phase', Output);

  if ExitCode <> 0 then
    Exit;

  PhaseLine := Trim(Output);

  // Handle "none" — no dependencies
  if LowerCase(PhaseLine) = 'none' then
  begin
    Result.Valid := True;
    Result.AfterGoal := bgUnknown;
    Exit;
  end;

  // Handle "after:<goal>" format
  if StartsStr('after:', LowerCase(PhaseLine)) then
    PhaseLine := Copy(PhaseLine, Length('after:'), Length(PhaseLine) - Length('after:'));

  // Parse the goal name
  Result.AfterGoal := TArgumentParser.GoalFromString(PhaseLine);
  Result.Valid := Result.AfterGoal <> bgUnknown;
end;

{ TPluginCommand }

constructor TPluginCommand.Create(AConfig: TProjectConfig; AProfileIds: TStringList;
  const AExecutablePath, AGoalName: string; AAfterGoal: TBuildGoal;
  ARegistry: TModuleRegistry = nil);
begin
  inherited Create(AConfig, AProfileIds);
  FExecutablePath := AExecutablePath;
  FGoalName := AGoalName;
  FAfterGoal := AAfterGoal;
  FRegistry := ARegistry;
end;

function TPluginCommand.GetName: string;
begin
  Result := FGoalName;
end;

function TPluginCommand.GetDependencies: TBuildCommandList;
var
  Dep: TBuildCommand;
begin
  Result := TBuildCommandList.Create();
  try
    Dep := nil;
    case FAfterGoal of
      bgClean:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'clean')
        else
          Dep := TCleanCommand.Create(Config, ProfileIds);
      bgProcessResources:
        Dep := TProcessResourcesCommand.Create(Config, Config.ResourcesConfig,
          Config.BuildConfig.OutputDirectory);
      bgCompile:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'compile')
        else
          Dep := TCompileCommand.Create(Config, ProfileIds);
      bgProcessTestResources:
        Dep := TProcessTestResourcesCommand.Create(Config, Config.TestResourcesConfig,
          Config.BuildConfig.OutputDirectory);
      bgTestCompile:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'test-compile')
        else
          Dep := TTestCompileCommand.Create(Config, ProfileIds);
      bgTest:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'test')
        else
          Dep := TTestCommand.Create(Config, ProfileIds);
      bgPackage:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'package')
        else
          Dep := TPackageCommand.Create(Config, ProfileIds);
      bgSourcePackage:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'source-package')
        else
          Dep := TSourcePackageCommand.Create(Config, ProfileIds);
      bgInstall:
        if FRegistry <> nil then
          Dep := TReactorCommand.Create(Config, ProfileIds, FRegistry, 'install')
        else
          Dep := TInstallCommand.Create(Config, ProfileIds);
    end;
    if Dep <> nil then
      Result.Add(Dep);
  except
    Result.Free();
    raise;
  end;
end;

function TPluginCommand.Execute: Int;
var
  ProfileStr: string;
  Args: TList<string>;
  Env: TStringList;
  I: Int;
begin
  TUtils.LogInfo('Executing plugin: ' + FGoalName);

  // Build comma-separated profiles string
  ProfileStr := '';
  for I := 0 to ProfileIds.Count - 1 do
  begin
    if I > 0 then
      ProfileStr := ProfileStr + ',';
    ProfileStr := ProfileStr + ProfileIds[I];
  end;

  Args := TList<string>.Create();
  Args.Add(TUtils.CurrentDir());

  // The inherited environment plus the plugin's variables
  Env := TStringList.Create();
  Env.Add('PASBUILD_PROJECT_DIR=' + TUtils.CurrentDir());
  Env.Add('PASBUILD_PROJECT_FILE=project.xml');
  Env.Add('PASBUILD_PROFILES=' + ProfileStr);
  if Verbose then
    Env.Add('PASBUILD_VERBOSE=1')
  else
    Env.Add('PASBUILD_VERBOSE=0');

  try
    // Stream plugin output to the console
    Result := TUtils.RunProcess(FExecutablePath, Args, '', Env,
      procedure(const AChunk: string)
      begin
        Write(AChunk);
      end);
  except
    on E: Exception do
    begin
      TUtils.LogError('Failed to execute plugin: ' + E.Message);
      Result := 1;
    end;
  end;

  if Result = 0 then
    TUtils.LogInfo('Plugin ' + FGoalName + ' completed successfully')
  else
    TUtils.LogError('Plugin ' + FGoalName + ' failed with exit code ' + IntToStr(Result));
end;

end.
