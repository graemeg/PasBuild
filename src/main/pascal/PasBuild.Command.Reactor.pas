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
  Classes, SysUtils, Generics.Collections, IO.Process,
  PasBuild.Types,
  PasBuild.Command,
  PasBuild.Command.Clean,
  PasBuild.Command.Compile,
  PasBuild.Command.Test,
  PasBuild.Command.Package,
  PasBuild.Command.Install,
  PasBuild.Dependencies,
  PasBuild.Reactor.Parallel,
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
    FThreads: Int;             { Modules built at once; 1 = in this process, one after another }
    FReactorChild: Boolean;    { Build only FSelectedModule, for a parallel reactor's child }
    FChildExecutable: string;  { The pasbuild a parallel build runs for each module }
    FChildArgs: TStringList;   { Options every child gets (profiles, -f, compiler, ...) }
    FChildEnvironment: TStringList;  { NAME=VALUE overrides for the children's environment }
    procedure AddResult(const AName: string; AStatus: TModuleStatus; AElapsedSecs: Float64);
    function ExecuteParallel(BuildOrder: TList<TModuleInfo>): Int;
    function ResolveExternalDependencies(AModule: TModuleInfo): Boolean;
    function StartChild(AModule: TModuleInfo): TSubprocess;
    procedure RecordResult(AFinished: TDictionary<string, TModuleResult>;
      const AName: string; AStatus: TModuleStatus; ASecs: Float64);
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
    { How many modules are built at once (-T, <threads>).  Above 1 each
      module is built by a child pasbuild (ChildExecutable, with ChildArgs),
      started once every module it depends on has been built. }
    property Threads: Int read FThreads write FThreads;
    property ReactorChild: Boolean read FReactorChild write FReactorChild;
    property ChildExecutable: string read FChildExecutable write FChildExecutable;
    property ChildArgs: TStringList read FChildArgs;
    property ChildEnvironment: TStringList read FChildEnvironment;
  end;

implementation

type
  { A module a parallel build is running in a child pasbuild }
  TRunningModule = class
  public
    Module: TModuleInfo;
    Process: TSubprocess;
    Output: TStringBuilder;
    StartMs: Int64;
  end;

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
  FThreads := 1;
  FReactorChild := False;
  FChildExecutable := '';
  FChildArgs := TStringList.Create();
  FChildEnvironment := TStringList.Create();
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

    { A parallel build's child builds only its module: the parent has
      already built every module it depends on }
    if FReactorChild then
      for I := BuildOrder.Count - 1 downto 0 do
        if not SameText(TModuleInfo(BuildOrder[I]).Name, FSelectedModule) then
          BuildOrder.Delete(I);

    ModuleCount := BuildOrder.Count;

    if ModuleCount = 0 then
    begin
      if FSelectedModule <> '' then
        TUtils.LogError('Selected module not found or has no dependencies: ' + FSelectedModule);
      Exit(1);
    end;

    { Several modules at once: each in a child pasbuild }
    if (FThreads > 1) and not FReactorChild then
      Exit(ExecuteParallel(BuildOrder));

    { Print reactor build order }
    if not FReactorChild then
    begin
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
    end;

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

      { Print Maven-style module header (a child's parent prints it) }
      if not FReactorChild then
      begin
        TUtils.LogInfo('');
        TUtils.LogSeparator();
        TUtils.LogInfo('Building ' + Module.Name + ' [' + IntToStr(I + 1) + '/' + IntToStr(ModuleCount) + ']');
        TUtils.LogSeparator();
      end;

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

          'check':
            ModuleCommand := TCheckCommand.Create(ModuleConfig, FProfileIds);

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
              if not FReactorChild then
              begin
                TUtils.LogSeparator();
                TUtils.LogInfo(Format('BUILD SUCCESS [%7.3f s]', [ElapsedSecs]));
                TUtils.LogSeparator();
              end;
            end
            else
            begin
              ElapsedSecs := (InstantNow().ToUnixMillis() - ModuleStartTime) / 1000.0;
              Inc(FModulesFailed);
              Result := 1;
              AddResult(Module.Name, msFailure, ElapsedSecs);
              if not FReactorChild then
              begin
                TUtils.LogSeparator();
                TUtils.LogInfo(Format('BUILD FAILURE [%7.3f s]', [ElapsedSecs]));
                TUtils.LogSeparator();
              end;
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
    if not FReactorChild then
      PrintReactorSummary((InstantNow().ToUnixMillis() - OverallStartTime) / 1000.0);

    if FModulesFailed > 0 then
      Result := 1;

  finally
    BuildOrder.Free();
  end;
end;

{ Resolve AModule's <dependencies> from the repositories.  A parallel build
  does this for every module before it starts any, so two children never
  fetch the same package into the local repository at once. }
function TReactorCommand.ResolveExternalDependencies(AModule: TModuleInfo): Boolean;
var
  DepResolver: TDependencyResolver;
begin
  Result := True;
  if (AModule.Config = nil) or (AModule.Config.Dependencies.Count = 0) then
    Exit;
  DepResolver := TDependencyResolver.CreateConfigured(AModule.Config.Repositories);
  try
    DepResolver.Verbose := FVerbose;
    DepResolver.ResolveDependencies(AModule.Config);
  except
    on E: EDependencyError do
    begin
      TUtils.LogError(E.Message);
      Result := False;
    end;
  end;
end;

{ A child pasbuild building AModule alone: the goal, the options every
  child gets, and -m with --reactor-child.  It runs in the aggregator's
  directory, with its output (stdout and stderr) read by the caller. }
function TReactorCommand.StartChild(AModule: TModuleInfo): TSubprocess;
var
  I, Eq: Int;
begin
  Result := TSubprocess.Create(FChildExecutable);
  Result.Args.Add(FGoalName);
  for I := 0 to FChildArgs.Count - 1 do
    Result.Args.Add(FChildArgs[I]);
  Result.Args.Add('-m');
  Result.Args.Add(AModule.Name);
  Result.Args.Add('--reactor-child');
  Result.WorkingDirectory := TUtils.CurrentDir();
  for I := 0 to FChildEnvironment.Count - 1 do
  begin
    Eq := Pos('=', FChildEnvironment[I]);
    if Eq > 0 then
      Result.Environment[Copy(FChildEnvironment[I], 0, Eq)] :=
        Copy(FChildEnvironment[I], Eq + 1, Length(FChildEnvironment[I]) - Eq - 1);
  end;
  Result.Start();
end;

{ A parallel build's result for module AName, kept in AFinished until the
  summary puts them in build order }
procedure TReactorCommand.RecordResult(AFinished: TDictionary<string, TModuleResult>;
  const AName: string; AStatus: TModuleStatus; ASecs: Float64);
var
  MR: TModuleResult;
begin
  MR.Name := AName;
  MR.Status := AStatus;
  MR.ElapsedSecs := ASecs;
  AFinished[AName] := MR;
  case AStatus of
    msSuccess: Inc(FModulesBuilt);
    msFailure: Inc(FModulesFailed);
    msSkipped: Inc(FModulesSkipped);
  end;
end;

{ Build the modules of BuildOrder FThreads at a time, each in a child
  pasbuild started once every module it depends on has been built.  A
  module's output is held until it finishes and then printed as one block,
  so modules never interleave.  The first failure starts no further module
  (the running ones finish); the modules never started are SKIPPED. }
function TReactorCommand.ExecuteParallel(BuildOrder: TList<TModuleInfo>): Int;
var
  Scheduler: TReactorScheduler;
  Running: TList<TRunningModule>;
  Finished: TDictionary<string, TModuleResult>;
  Module: TModuleInfo;
  R: TRunningModule;
  Res: TModuleResult;
  NotStarted: TStringList;
  I, Done, Total, ExitCode: Int;
  Name, OutText, ErrText: string;
  OverallStartTime: Int64;
  Activity, Open, Ok: Boolean;
  ElapsedSecs: Float64;

begin
  Result := 0;
  OverallStartTime := InstantNow().ToUnixMillis();
  Scheduler := TReactorScheduler.Create();
  Running := TList<TRunningModule>.Create();
  Finished := TDictionary<string, TModuleResult>.Create();

  TUtils.LogSeparator();
  TUtils.LogInfo(Format('Reactor Build Order (%d modules, %d at a time):',
    [BuildOrder.Count, FThreads]));
  TUtils.LogInfo('');
  for I := 0 to BuildOrder.Count - 1 do
    TUtils.LogInfo(TModuleInfo(BuildOrder[I]).Name);
  TUtils.LogSeparator();
  if FVerbose then
    DisplayDependencyGraph();

  { What needs no child: aggregators, applications under install, modules
    without a config; and every external dependency, fetched up front }
  Ok := True;
  for I := 0 to BuildOrder.Count - 1 do
  begin
    Module := TModuleInfo(BuildOrder[I]);
    if (Module.Config <> nil) and (Module.Config.BuildConfig.ProjectType = ptPom) then
      RecordResult(Finished, Module.Name, msSkipped, 0)
    else if Module.Config = nil then
    begin
      TUtils.LogError('Module config not loaded: ' + Module.Name);
      RecordResult(Finished, Module.Name, msFailure, 0);
      Ok := False;
    end
    else if (FGoalName = 'install') and
            (Module.Config.BuildConfig.ProjectType = ptApplication) then
      RecordResult(Finished, Module.Name, msSkipped, 0)
    else if not ResolveExternalDependencies(Module) then
    begin
      RecordResult(Finished, Module.Name, msFailure, 0);
      Ok := False;
    end
    else
      Scheduler.AddModule(Module.Name, Module.Dependencies);
  end;

  Total := Scheduler.ModuleCount();
  Done := 0;
  { A module that failed before the build started stops it, as the first
    failure of a serial build does }
  if not Ok then
    Scheduler.Stop();

  while not Scheduler.IsDone() do
  begin
    { Start every module that is ready, up to FThreads at once }
    while (Running.Count < FThreads) and Scheduler.TakeNext(Name) do
    begin
      Module := FRegistry.FindModuleByName(Name);
      R := TRunningModule.Create();
      R.Module := Module;
      R.Output := TStringBuilder.Create();
      R.StartMs := InstantNow().ToUnixMillis();
      try
        R.Process := StartChild(Module);
        Running.Add(R);
      except
        on E: Exception do
        begin
          TUtils.LogError('Cannot start a build of ' + Name + ': ' + E.Message);
          RecordResult(Finished, Name, msFailure, 0);
          Scheduler.Finish(Name, False);
        end;
      end;
    end;

    { Collect output; a module whose pipes have closed has finished }
    Activity := False;
    for I := Running.Count - 1 downto 0 do
    begin
      R := Running[I];
      repeat
        Open := R.Process.Read(0, OutText, ErrText);
        if (OutText <> '') or (ErrText <> '') then
        begin
          R.Output.Append(OutText);
          R.Output.Append(ErrText);
          Activity := True;
        end;
      until (not Open) or ((OutText = '') and (ErrText = ''));
      if Open then
        Continue;

      ExitCode := R.Process.WaitForExit();
      ElapsedSecs := (InstantNow().ToUnixMillis() - R.StartMs) / 1000.0;
      Inc(Done);
      TUtils.LogInfo('');
      TUtils.LogSeparator();
      TUtils.LogInfo('Building ' + R.Module.Name + ' [' + IntToStr(Done) + '/' +
        IntToStr(Total) + ']');
      TUtils.LogSeparator();
      Write(R.Output.ToString());
      TUtils.LogSeparator();
      if ExitCode = 0 then
      begin
        RecordResult(Finished, R.Module.Name, msSuccess, ElapsedSecs);
        TUtils.LogInfo(Format('BUILD SUCCESS [%7.3f s]', [ElapsedSecs]));
      end
      else
      begin
        RecordResult(Finished, R.Module.Name, msFailure, ElapsedSecs);
        TUtils.LogInfo(Format('BUILD FAILURE [%7.3f s]', [ElapsedSecs]));
      end;
      TUtils.LogSeparator();
      Scheduler.Finish(R.Module.Name, ExitCode = 0);
      Running.Delete(I);
      Activity := True;
    end;

    if not Activity then
      Sleep(10);
  end;

  NotStarted := Scheduler.NotStarted();
  for I := 0 to NotStarted.Count - 1 do
    RecordResult(Finished, NotStarted[I], msSkipped, 0);

  { The summary lists the modules in build order }
  for I := 0 to BuildOrder.Count - 1 do
    if Finished.TryGetValue(TModuleInfo(BuildOrder[I]).Name, Res) then
      FResults.Add(Res);

  PrintReactorSummary((InstantNow().ToUnixMillis() - OverallStartTime) / 1000.0);

  if FModulesFailed > 0 then
    Result := 1;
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
