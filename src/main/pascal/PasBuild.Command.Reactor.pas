{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.Reactor;

interface

uses
  DateUtils,
  StrUtils,
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Command,
  PasBuild.Command.Clean,
  PasBuild.Command.Compile,
  PasBuild.Command.Test,
  PasBuild.Command.Package,
  PasBuild.Command.Install,
  PasBuild.Dependencies,
  PasBuild.Utils;

type
  TModuleStatus = (msSuccess, msFailure, msSkipped);

  TModuleResult = record
    Name: string;
    Status: TModuleStatus;
    ElapsedSecs: Float64;
  end;

  { TReactorCommand - Executes a goal on all modules in build order }
  TReactorCommand = class(TBuildCommand)
  private
    FRegistry: TModuleRegistry;
    FGoalName: string;
    FModulesBuilt: Int;
    FModulesFailed: Int;
    FModulesSkipped: Int;
    FSelectedModule: string;  // Empty = all modules, otherwise build only this module + dependencies
    FResults: TList<TModuleResult>;  { Per-module build results for reactor summary }
    procedure AddResult(const AName: string; AStatus: TModuleStatus; AElapsedSecs: Float64);
    procedure DisplayDependencyGraph;
    procedure FilterBuildOrderForSelectedModule(BuildOrder: TList<TModuleInfo>);
    procedure PrintReactorSummary(ATotalSecs: Float64);
  protected
    function GetName: string; override;
  public
    constructor Create(AConfig: TProjectConfig; AProfileIds: TStringList;
      ARegistry: TModuleRegistry; const AGoalName: string; const ASelectedModule: string = ''); reintroduce;
    destructor Destroy; override;

    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;

    property Registry: TModuleRegistry read FRegistry;
    property GoalName: string read FGoalName;
    property ModulesBuilt: Int read FModulesBuilt;
    property ModulesFailed: Int read FModulesFailed;
    property ModulesSkipped: Int read FModulesSkipped;
    property SelectedModule: string read FSelectedModule write FSelectedModule;
  end;

implementation

type

{ TReactorCommand }

constructor TReactorCommand.Create(AConfig: TProjectConfig; AProfileIds: TStringList;
  ARegistry: TModuleRegistry; const AGoalName: string; const ASelectedModule: string = '');
begin
  inherited Create(AConfig, AProfileIds);
  FRegistry := ARegistry;
  FGoalName := AGoalName;
  FSelectedModule := ASelectedModule;
  FModulesBuilt := 0;
  FModulesFailed := 0;
  FModulesSkipped := 0;
  FResults := TList<TModuleResult>.Create();
end;

procedure TReactorCommand.AddResult(const AName: string; AStatus: TModuleStatus; AElapsedSecs: Float64);
var
  R: TModuleResult;
begin
  R.Name := AName;
  R.Status := AStatus;
  R.ElapsedSecs := AElapsedSecs;
  FResults.Add(R);
end;

destructor TReactorCommand.Destroy;
var
  I: Int;
begin
  { Registry is not owned by this command - it's passed in }
  inherited Destroy();
end;

function TReactorCommand.GetName: string;
begin
  Result := 'reactor-' + FGoalName;
end;

procedure TReactorCommand.DisplayDependencyGraph;
var
  I: Int;
  Module: TModuleInfo;
  J: Int;
begin
  TUtils.LogInfo('Dependency Graph:');
  TUtils.LogInfo('');

  for I := 0 to FRegistry.Modules.Count - 1 do
  begin
    Module := TModuleInfo(FRegistry.Modules[I]);

    if Module.Dependencies.Count = 0 then
      TUtils.LogInfo(Module.Name + ' (no dependencies)')
    else
    begin
      TUtils.LogInfo(Module.Name + ' (depends on: ' + Module.Dependencies.CommaText + ')');

      { Show dependency tree with indentation }
      for J := 0 to Module.Dependencies.Count - 1 do
      begin
        TUtils.LogInfo('  └─ ' + Module.Dependencies[J]);
      end;
    end;
  end;

  TUtils.LogInfo('');
end;

procedure TReactorCommand.FilterBuildOrderForSelectedModule(BuildOrder: TList<TModuleInfo>);
var
  I: Int;
  Names: string;
  Module: TModuleInfo;
begin
  FRegistry.FilterBuildOrder(BuildOrder, FSelectedModule);
  if BuildOrder.Count = 0 then
  begin
    Names := '';
    for I := 0 to FRegistry.Modules.Count - 1 do
    begin
      Module := TModuleInfo(FRegistry.Modules[I]);
      if Names <> '' then
        Names := Names + ', ';
      Names := Names + Module.Name;
    end;
    TUtils.LogError('Module not found: ' + FSelectedModule);
    TUtils.LogError('Available modules: ' + Names);
    TUtils.LogError('Hint: -m expects a module name (from <name> in project.xml), not a directory path');
  end;
end;

function TReactorCommand.Execute: Int;
var
  BuildOrder: TList<TModuleInfo>;
  I: Int;
  Module: TModuleInfo;
  ModuleCount: Int;
  ModuleConfig: TProjectConfig;
  ModuleCommand: TBuildCommand;
  ModuleExecutor: TCommandExecutor;
  DepResolver: TDependencyResolver;
  CurrentDir: string;
  OriginalDir: string;
  OverallStartTime: Int64;
  ModuleStartTime: Int64;
  ElapsedSecs: Float64;
  R: TModuleResult;
begin
  Result := 0;
  FModulesBuilt := 0;
  FModulesFailed := 0;
  FModulesSkipped := 0;

  { Get build order from registry }
  BuildOrder := FRegistry.GetBuildOrder();
  try
    { Filter to selected module if specified }
    if FSelectedModule <> '' then
    begin
      FilterBuildOrderForSelectedModule(BuildOrder);
    end;

    ModuleCount := BuildOrder.Count;

    if ModuleCount = 0 then
    begin
      if FSelectedModule <> '' then
        TUtils.LogError('Selected module not found or has no dependencies: ' + FSelectedModule);
      Exit(1);
    end;

    { Print reactor build order }
    TUtils.LogSeparator();
    if FSelectedModule <> '' then
      TUtils.LogInfo('Reactor Build Order (selected: ' + FSelectedModule + '):')
    else
      TUtils.LogInfo('Reactor Build Order:');
    TUtils.LogInfo('');
    for I := 0 to BuildOrder.Count - 1 do
    begin
      Module := TModuleInfo(BuildOrder[I]);
      TUtils.LogInfo(Module.Name);
    end;
    TUtils.LogSeparator();

    { Display dependency graph in verbose mode }
    if FVerbose then
      DisplayDependencyGraph();

    { Save current directory for restoration }
    OriginalDir := TUtils.CurrentDir();

    { Record overall build start time }
    OverallStartTime := InstantNow().ToUnixMillis();

    { Build each module in order }
    for I := 0 to BuildOrder.Count - 1 do
    begin
      Module := TModuleInfo(BuildOrder[I]);

      { Print Maven-style module header }
      TUtils.LogInfo('');
      TUtils.LogSeparator();
      TUtils.LogInfo('Building ' + Module.Name + ' [' + IntToStr(I + 1) + '/' + IntToStr(ModuleCount) + ']');
      TUtils.LogSeparator();

      { Record module build start time }
      ModuleStartTime := InstantNow().ToUnixMillis();

      { Skip aggregators (pom packaging) }
      if (Module.Config <> nil) and (Module.Config.BuildConfig.ProjectType = ptPom) then
      begin
        TUtils.LogInfo('Skipping aggregator module: ' + Module.Name);
        Inc(FModulesSkipped);
        AddResult(Module.Name, msSkipped, 0);
        Continue;
      end;

      if Module.Config = nil then
      begin
        TUtils.LogError('Module config not loaded: ' + Module.Name);
        Inc(FModulesFailed);
        Result := 1;
        AddResult(Module.Name, msFailure, 0);
        Continue;
      end;

      { Only libraries are installed; an application has nothing another
        project could depend on, so it is not even compiled for install. }
      if (FGoalName = 'install') and
         (Module.Config.BuildConfig.ProjectType = ptApplication) then
      begin
        TUtils.LogInfo('Skipping application module (only libraries are installed): ' +
                       Module.Name);
        Inc(FModulesSkipped);
        AddResult(Module.Name, msSkipped, 0);
        Continue;
      end;

      { Resolve artifacts for this module (add inter-module dependency paths) }
      FRegistry.ResolveArtifacts(Module);

      { Resolve external dependencies from local repository }
      if Assigned(Module.Config) and (Module.Config.Dependencies.Count > 0) then
      begin
        DepResolver := nil;
        try
          try
            DepResolver := TDependencyResolver.CreateConfigured(
              Module.Config.Repositories);
            DepResolver.Verbose := FVerbose;
            DepResolver.ResolveDependencies(Module.Config);
          except
            on E: EDependencyError do
            begin
              TUtils.LogError(E.Message);
              Inc(FModulesFailed);
              AddResult(Module.Name, msFailure, 0);
              Continue;
            end;
          end;
        finally
          DepResolver.Free();
        end;
      end;

      { Change to module directory }
      CurrentDir := Module.Path;
      try
        SetCurrentDir(CurrentDir);
      except
        TUtils.LogError('Failed to change to module directory: ' + CurrentDir);
        Inc(FModulesFailed);
        Result := 1;
        AddResult(Module.Name, msFailure, 0);
        Continue;
      end;

      { Create appropriate command for this module based on goal }
      ModuleConfig := Module.Config;
      ModuleCommand := nil;
      ModuleExecutor := TCommandExecutor.Create();
      try
        case FGoalName of
          'clean':
            ModuleCommand := TCleanCommand.Create(ModuleConfig, FProfileIds);

          'compile':
            ModuleCommand := TCompileCommand.Create(ModuleConfig, FProfileIds);

          'test-compile':
            ModuleCommand := TTestCompileCommand.Create(ModuleConfig, FProfileIds);

          'test':
            ModuleCommand := TTestCommand.Create(ModuleConfig, FProfileIds);

          'install':
          begin
            ModuleCommand := TInstallCommand.Create(ModuleConfig, FProfileIds);
            TInstallCommand(ModuleCommand).ModuleRegistry := FRegistry;
          end;

          'package':
          begin
            { For aggregated packaging, only compile modules.
              Package aggregation happens at aggregator level via TAggregatedPackageCommand. }
            ModuleCommand := TCompileCommand.Create(ModuleConfig, FProfileIds);
          end;

          else
          begin
            TUtils.LogError('Unsupported goal in reactor: ' + FGoalName);
            Inc(FModulesFailed);
            Result := 1;
            AddResult(Module.Name, msFailure, 0);
            Continue;
          end;
        end;

        { Execute module's command }
        if Assigned(ModuleCommand) then
        begin
          try
            ModuleCommand.Verbose := FVerbose;
            if ModuleExecutor.Execute(ModuleCommand) = 0 then
            begin
              ElapsedSecs := (InstantNow().ToUnixMillis() - ModuleStartTime) / 1000.0;
              Inc(FModulesBuilt);
              AddResult(Module.Name, msSuccess, ElapsedSecs);
              TUtils.LogSeparator();
              TUtils.LogInfo(Format('BUILD SUCCESS [%7.3f s]', [ElapsedSecs]));
              TUtils.LogSeparator();
            end
            else
            begin
              ElapsedSecs := (InstantNow().ToUnixMillis() - ModuleStartTime) / 1000.0;
              Inc(FModulesFailed);
              Result := 1;
              AddResult(Module.Name, msFailure, ElapsedSecs);
              TUtils.LogSeparator();
              TUtils.LogInfo(Format('BUILD FAILURE [%7.3f s]', [ElapsedSecs]));
              TUtils.LogSeparator();
              { Stop reactor build on first failure (fail-fast) }
              Break;
            end;
          finally
            ModuleCommand.Free();
          end;
        end;

      finally
        ModuleExecutor.Free();
      end;
    end;

    { Restore original directory }
    try
      SetCurrentDir(OriginalDir);
    except
      { Ignore errors restoring directory }
    end;

    { Print reactor summary }
    PrintReactorSummary((InstantNow().ToUnixMillis() - OverallStartTime) / 1000.0);

    if FModulesFailed > 0 then
      Result := 1;

  finally
    BuildOrder.Free();
  end;
end;

procedure TReactorCommand.PrintReactorSummary(ATotalSecs: Float64);
var
  I: Int;
  R: TModuleResult;
  MaxNameLen, DotCount: Int;
  ModuleName, Dots, StatusStr, Line: string;
begin
  { Find longest module name for dot alignment }
  MaxNameLen := 0;
  for I := 0 to FResults.Count - 1 do
  begin
    R := FResults[I];
    if Length(R.Name) > MaxNameLen then
      MaxNameLen := Length(R.Name);
  end;

  TUtils.LogSeparator();
  TUtils.LogInfo('Reactor Summary:');
  TUtils.LogInfo('');

  for I := 0 to FResults.Count - 1 do
  begin
    R := FResults[I];
    ModuleName := R.Name;

    { Pad with dots so all status columns align }
    DotCount := MaxNameLen - Length(ModuleName) + 4;
    Dots := DupeString('.', DotCount);

    case R.Status of
      msSuccess: StatusStr := 'SUCCESS';
      msFailure: StatusStr := 'FAILURE';
      msSkipped: StatusStr := 'SKIPPED';
    end;

    if R.Status = msSkipped then
      Line := ModuleName + ' ' + Dots + ' ' + StatusStr
    else
      Line := ModuleName + ' ' + Dots + ' ' + StatusStr + Format(' [%7.3f s]', [R.ElapsedSecs]);

    TUtils.LogInfo(Line);
  end;

  TUtils.LogSeparator();
  if FModulesFailed = 0 then
    TUtils.LogInfo('BUILD SUCCESS')
  else
    TUtils.LogInfo('BUILD FAILURE');
  TUtils.LogSeparator();
  TUtils.LogInfo(Format('Total time: %.3f s', [ATotalSecs]));
  TUtils.LogSeparator();
end;

function TReactorCommand.GetDependencies: TBuildCommandList;
begin
  { Reactor builds have no build-goal dependencies (no pre-requisite goals) }
  Result := TBuildCommandList.Create();
end;

end.
