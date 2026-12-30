{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

program PasBuild;

uses
  SysUtils,
  PasBuild.Types,
  PasBuild.Config,
  PasBuild.CLI,
  PasBuild.Utils.Console,
  PasBuild.UpToDate,
  PasBuild.Command,
  PasBuild.Command.Clean,
  PasBuild.Command.ProcessResources,
  PasBuild.Command.Compile,
  PasBuild.Command.ProcessTestResources,
  PasBuild.Command.Test,
  PasBuild.Command.Package,
  PasBuild.Command.SourcePackage,
  PasBuild.Command.AggregatedPackage,
  PasBuild.Command.AggregatedSourcePackage,
  PasBuild.Command.Install,
  PasBuild.Command.Publish,
  PasBuild.Command.Init,
  PasBuild.Command.Reactor,
  PasBuild.Reactor.Parallel,
  PasBuild.Command.DependencyTree,
  PasBuild.Command.Resolve,
  PasBuild.ModuleDiscovery,
  PasBuild.Repository,
  PasBuild.Dependencies,
  PasBuild.Plugin,
  PasBuild.Utils,
  PasBuild.Settings,
  PasBuild.Compiler.Factory;

var
  Args: TCommandLineArgs;
  Config: TProjectConfig;
  Executor: TCommandExecutor;
  Command: TBuildCommand;
  Registry: TModuleRegistry;
  SelectedInfo: TModuleInfo;
  Resolver: TDependencyResolver;
  AggregatorDir: string;
  ProjectDir, OriginalDir: string;
  PluginPath: string;
  PhaseInfo: TPluginPhaseInfo;
  CompilerPath: string;
  EnvCompiler: string;
  DeclaredCompilerPath, DeclaredKind: string;
  SelfExe: string;

{ The kind of compiler AExecutable is ('fpc' or 'blaise'), for the choice
  a project's <compilers> makes. }
function KindOfExecutable(const AExecutable: string): string;
begin
  Result := TCompilerBackendFactory.KindOf(AExecutable);
end;

{ The active compiler for the log: its kind and executable, AReason, and
  whether it was found. }
function CompilerDescription(const APath, AReason: string): string;
begin
  Result := TUtils.GetCompilerBackend().Name() + ' (' + APath + ')' + AReason;
  if not TUtils.GetCompilerBackend().Found then
    Result := Result + ', not found';
end;

{ Absolute, when APath names a directory: relative paths would break once
  the run changes into a module directory.  A bare name ('fpc') is left for
  the PATH. }
function CompilerPathForRun(const APath: string): string;
begin
  Result := APath;
  if (Pos('/', Result) >= 0) or (Pos('\', Result) >= 0) then
    Result := ExpandFileName(Result);
end;

{ AReactor builds the modules -T (else <threads>) gives at once.  Above
  one, every module is built by a child of this pasbuild, which gets the
  options of this run: the project file, profiles, compiler, colour. }
procedure ConfigureReactor(AReactor: TReactorCommand);
var
  Profiles: string;
  I: Int;
begin
  AReactor.ReactorChild := Args.ReactorChild;
  if Args.ReactorChild then
    Exit;
  AReactor.Threads := ResolveThreadCount(Args.Threads, Config.BuildConfig.Threads, CpuCount());
  if AReactor.Threads <= 1 then
    Exit;

  AReactor.ChildExecutable := SelfExe;
  AReactor.ChildArgs.Add('-f');
  AReactor.ChildArgs.Add(ExpandFileName(Args.ProjectFile));
  if Args.ProfileIds.Count > 0 then
  begin
    Profiles := '';
    for I := 0 to Args.ProfileIds.Count - 1 do
    begin
      if I > 0 then
        Profiles := Profiles + ',';
      Profiles := Profiles + Args.ProfileIds[I];
    end;
    AReactor.ChildArgs.Add('-p');
    AReactor.ChildArgs.Add(Profiles);
  end;
  if Args.CompilerExecutable <> '' then
  begin
    AReactor.ChildArgs.Add('--compiler');
    AReactor.ChildArgs.Add(CompilerPath);
  end;
  if Args.SkipUpToDate then
    AReactor.ChildArgs.Add('--skip-up-to-date');
  if Args.VerifyUpToDate then
    AReactor.ChildArgs.Add('--verify-up-to-date');
  if Args.Force then
    AReactor.ChildArgs.Add('--force');
  if Args.NoIncremental then
    AReactor.ChildArgs.Add('--no-incremental');
  if Args.OfflineMode then
    AReactor.ChildArgs.Add('--offline');
  if Args.ForceFetch then
    AReactor.ChildArgs.Add('--force-fetch');
  if Args.Verbose then
    AReactor.ChildArgs.Add('-v');
  { A child writes into a pipe: it colours its output as this run would }
  AReactor.ChildArgs.Add('--color');
  if ShouldColor(GetColorMode(), StdOutIsConsole(), GetEnvironmentVariable('NO_COLOR')) then
    AReactor.ChildArgs.Add('always')
  else
    AReactor.ChildArgs.Add('never');
  { The environment's compiler, made absolute, as the children start in
    the aggregator's directory }
  if EnvCompiler <> '' then
    AReactor.ChildEnvironment.Add('PASBUILD_COMPILER=' + EnvCompiler);
end;

{ The whole run; its result is the process exit code. }
function RunPasBuild(): Int;
begin
  Result := 0;
  // This pasbuild, for a parallel build's children: resolved before any
  // change of directory, as argv[0] may be relative
  SelfExe := TUtils.GetSelfExePath();
  // Parse command line arguments
  Args := TArgumentParser.ParseArguments();
  SetColorMode(Args.ColorMode);
  TBuildStamp.SkipUpToDate := Args.SkipUpToDate or Args.VerifyUpToDate;
  TBuildStamp.Verify := Args.VerifyUpToDate;
  TBuildStamp.Force := Args.Force;

  // Suppress informational output for machine-consumable commands
  TUtils.QuietMode := Args.Goal = bgResolve;

  // A parallel build's child: the parent has said all of this already
  if (not TUtils.QuietMode) and (not Args.ReactorChild) then
    TUtils.LogInfo('PasBuild ' + PASBUILD_VERSION + ' - Born ' + PASBUILD_BUILD_DATE + '. Raised by Graeme Geldenhuys.');


  // Resolve compiler executable and instantiate backend via factory.
  // Precedence: --compiler flag > PASBUILD_COMPILER env > PASBUILD_FPC env (deprecated) > 'fpc'.
  // A project that declares its <compilers> may change this once it is
  // loaded (below).
  begin
    EnvCompiler := GetEnvironmentVariable('PASBUILD_COMPILER');
    if (EnvCompiler = '') and (GetEnvironmentVariable('PASBUILD_FPC') <> '') then
    begin
      TUtils.LogWarning('PASBUILD_FPC is deprecated; use PASBUILD_COMPILER instead');
      EnvCompiler := GetEnvironmentVariable('PASBUILD_FPC');
    end;
    // Expand relative paths to absolute now, before SetCurrentDir changes CWD
    // to the module directory.
    if EnvCompiler <> '' then
      EnvCompiler := CompilerPathForRun(EnvCompiler);
    CompilerPath := CompilerPathForRun(TCompilerBackendFactory.ChooseExecutable(
      Args.CompilerExecutable, EnvCompiler, nil, nil, @KindOfExecutable));
    TUtils.SetCompilerBackend(TCompilerBackendFactory.CreateFromExecutable(CompilerPath));
    TUtils.GetCompilerBackend().NoIncremental := Args.NoIncremental;
    if not Args.ReactorChild then
      TUtils.LogInfo('Compiler: ' + CompilerDescription(CompilerPath, ''));
  end;

  // Handle help
  if Args.ShowHelp then
  begin
    if Args.ErrorMessage <> '' then
    begin
      TUtils.LogError(Args.ErrorMessage);
      WriteLn();
    end;
    TArgumentParser.ShowHelp();
    if Args.ErrorMessage <> '' then
      Result := 1
    else
      Result := 0;
    Exit;
  end;

  // A bad option stops the run: parsing ended at it, so every option after
  // it was never read either
  if Args.ErrorMessage <> '' then
  begin
    TUtils.LogError(Args.ErrorMessage);
    TUtils.LogError('Run "pasbuild --help" for the list of options');
    Result := 1;
    Exit;
  end;

  // Handle version
  if Args.ShowVersion then
  begin
    TArgumentParser.ShowVersion();
    Result := 0;
    Exit;
  end;

  // Handle license
  if Args.ShowLicense then
  begin
    TArgumentParser.ShowLicense();
    Result := 0;
    Exit;
  end;

  // Resolve project file path and change to its directory.
  // This allows running pasbuild from any directory using -f flag,
  // e.g.: pasbuild compile -f ../../../project.xml
  if Args.Goal <> bgInit then
  begin
    OriginalDir := TUtils.CurrentDir();
    ProjectDir := ExtractFilePath(ExpandFileName(Args.ProjectFile));
    if ProjectDir <> '' then
    begin
      if not SetCurrentDir(ProjectDir) then
      begin
        TUtils.LogError('Cannot change to project directory: ' + ProjectDir);
        Result := 1;
        Exit;
      end;
      if not SameText(ExcludeTrailingPathDelimiter(ProjectDir),
                      ExcludeTrailingPathDelimiter(OriginalDir)) then
        TUtils.LogInfo('Changing to project directory: ' + ExcludeTrailingPathDelimiter(ProjectDir));
      Args.ProjectFile := ExtractFileName(Args.ProjectFile);
    end;
  end;

  // If we appear to be inside a child module directory, walk up to find the
  // aggregator project root (Maven-style auto-detection).
  if Args.Goal <> bgInit then
  begin
    ProjectDir := TConfigLoader.FindProjectRoot(TUtils.CurrentDir());
    if ProjectDir <> '' then
    begin
      TUtils.LogInfo('Detected module directory - changing to project root: ' +
        ExcludeTrailingPathDelimiter(ProjectDir));
      if not SetCurrentDir(ProjectDir) then
      begin
        TUtils.LogError('Cannot change to project root: ' + ProjectDir);
        Result := 1;
        Exit;
      end;
    end;
  end;

  // Load project configuration (skip for init goal)
  // SOURCE_DATE_EPOCH fixes the build time (reproducible builds); a value
  // that is not a number of seconds fails the build before any goal runs
  if TUtils.SourceDateEpoch() <> '' then
  begin
    if not TUtils.IsValidSourceDateEpoch(TUtils.SourceDateEpoch()) then
    begin
      TUtils.LogError('SOURCE_DATE_EPOCH must be a whole number of seconds since 1970-01-01 UTC, not "'
        + TUtils.SourceDateEpoch() + '"');
      Result := 1;
      Exit;
    end;
    TUtils.LogInfo('Build time from SOURCE_DATE_EPOCH: ' + TUtils.BuildTimestamp() + 'Z');
  end;

  if Args.Goal = bgInit then
  begin
    // Init goal creates project.xml, so create empty config
    Config := TProjectConfig.Create();
  end
  else
  begin
    try
      Config := TConfigLoader.LoadProjectXML(Args.ProjectFile);
    except
    on E: EProjectConfigError do
    begin
      TUtils.LogError(E.Message);
      Result := 1;
      Exit;
    end;
    on E: Exception do
    begin
      TUtils.LogError('Failed to load ' + Args.ProjectFile + ': ' + E.Message);
      Result := 1;
      Exit;
    end;
    end;
  end;

  try
    // Validate configuration (skip for init goal)
    if Args.Goal <> bgInit then
    begin
      try
        TConfigLoader.ValidateConfig(Config);
      except
      on E: EProjectConfigError do
      begin
        TUtils.LogError(E.Message);
        Result := 1;
        Exit;
      end;
      end;
    end;

    // A project that declares its compilers is built by one of them:
    // PASBUILD_COMPILER when it is a declared kind, else the first declared
    // compiler, at its settings.xml path or by name on the PATH.  An
    // explicit --compiler is left as it is (and checked by compile).
    if (Args.Goal <> bgInit) and (Args.CompilerExecutable = '') and
       (Length(Config.Compilers) > 0) then
    begin
      DeclaredCompilerPath := CompilerPathForRun(TCompilerBackendFactory.ChooseExecutable('',
        EnvCompiler, Config.Compilers,
        TSettingsLoader.LoadSettings(TSettingsLoader.GetDefaultPath()).CompilerPaths,
        @KindOfExecutable));
      if DeclaredCompilerPath <> CompilerPath then
      begin
        CompilerPath := DeclaredCompilerPath;
        { PASBUILD_COMPILER is chosen only when it is a declared kind;
          anything else is the first declared compiler }
        if CompilerPath = EnvCompiler then
          DeclaredKind := ''
        else
          DeclaredKind := Config.Compilers[0].Name;
        TUtils.SetCompilerBackend(TCompilerBackendFactory.CreateFromExecutable(
          CompilerPath, DeclaredKind));
        TUtils.GetCompilerBackend().NoIncremental := Args.NoIncremental;
        if not Args.ReactorChild then
          TUtils.LogInfo('Compiler: ' + CompilerDescription(CompilerPath,
            ', as project.xml declares'));
      end;
    end;

    // Make CLI resolution flags visible to every resolver created later,
    // including those inside reactor and resolve commands
    TDependencyResolver.ConfigureGlobal(Args.OfflineMode, Args.ForceFetch);

    // Resolve external dependencies (for non-aggregator projects with <dependencies>)
    if (Args.Goal <> bgInit) and (Config.BuildConfig.ProjectType <> ptPom) and
       (Config.Dependencies.Count > 0) then
    begin
      Resolver := nil;
      try
        try
          Resolver := TDependencyResolver.CreateConfigured(Config.Repositories);
          Resolver.Verbose := Args.Verbose;
          Resolver.ResolveDependencies(Config);
        except
          on E: EDependencyError do
          begin
            TUtils.LogError(E.Message);
            Result := 1;
            Exit;
          end;
        end;
      finally
        Resolver.Free();
      end;
    end;

    // Create command executor
    Executor := TCommandExecutor.Create();
    Registry := nil;
    try
      Command := nil;

      // Check if this is a multi-module aggregator project (packaging=pom)
      // If so, discover modules and create reactor command
      if (Args.Goal <> bgInit) and (Config.BuildConfig.ProjectType = ptPom) then
      begin
        try
          // Discover all modules in this aggregator project
          // Resolve to absolute path in case relative path was provided
          AggregatorDir := ExpandFileName(Args.ProjectFile);
          if not FileExists(AggregatorDir) then
          begin
            // Maybe just the directory was passed, try appending project.xml
            AggregatorDir := ExpandFileName(IncludeTrailingPathDelimiter(Args.ProjectFile) + 'project.xml');
          end;
          Registry := TModuleDiscoverer.DiscoverModules(AggregatorDir,
            Args.ForceAllModules or (Args.SelectedModule <> ''));

          // Create reactor command to build all modules
          case Args.Goal of
            bgClean:
              Command := TReactorCommand.Create(Config, Args.ProfileIds, Registry, 'clean', Args.SelectedModule);

            bgCheck:
              Command := TReactorCommand.Create(Config, Args.ProfileIds, Registry, 'check', Args.SelectedModule);

            bgCompile:
              Command := TReactorCommand.Create(Config, Args.ProfileIds, Registry, 'compile', Args.SelectedModule);

            bgTestCompile:
              Command := TReactorCommand.Create(Config, Args.ProfileIds, Registry, 'test-compile', Args.SelectedModule);

            bgTest:
              Command := TReactorCommand.Create(Config, Args.ProfileIds, Registry, 'test', Args.SelectedModule);

            bgPackage:
              Command := TAggregatedPackageCommand.Create(Config, Args.ProfileIds, Registry, Args.SelectedModule);

            bgSourcePackage:
            begin
              { One module is packaged on its own, as publish does, so that
                its archive builds without the rest of the project; an
                aggregator module still gets the aggregated layout }
              SelectedInfo := nil;
              if Args.SelectedModule <> '' then
                SelectedInfo := Registry.FindModuleByName(Args.SelectedModule);
              if (SelectedInfo <> nil) and
                 (SelectedInfo.Config.BuildConfig.ProjectType <> ptPom) then
                Command := TSourcePackageCommand.CreateForModule(
                  Args.ProfileIds, Registry, Args.SelectedModule)
              else
                Command := TAggregatedSourcePackageCommand.Create(Config, Args.ProfileIds, Registry, Args.SelectedModule);
            end;

            bgInstall:
              Command := TReactorCommand.Create(Config, Args.ProfileIds, Registry, 'install', Args.SelectedModule);

            bgDependencyTree:
              Command := TDependencyTreeCommand.CreateMultiModule(
                Config, Args.ProfileIds, Registry, Args.SelectedModule);

            bgResolve:
              Command := TResolveCommand.CreateMultiModule(
                Config, Args.ProfileIds, Registry, Args.SelectedModule);

            bgPublish:
            begin
              if Args.SelectedModule = '' then
              begin
                TUtils.LogError('Cannot publish an aggregator project. ' +
                  'Use -m <module> to select a library module to publish.');
                Result := 1;
                Exit;
              end;
              try
                Command := TPublishCommand.CreateForModule(
                  Args.ProfileIds, Registry, Args.SelectedModule,
                  Args.ArchiveUrl, Args.RegistryId, Args.DryRun);
                TPublishCommand(Command).Sha256Override := Args.Sha256Override;
              except
                on E: EPublishError do
                begin
                  TUtils.LogError(E.Message);
                  Result := 1;
                  Exit;
                end;
              end;
            end;

            else
            begin
              // Not a built-in multi-module goal — try plugin resolution
              PluginPath := TPluginDiscovery.DiscoverPlugin(Args.GoalString);
              if PluginPath <> '' then
              begin
                PhaseInfo := TPluginDiscovery.QueryPluginPhase(PluginPath);
                if not PhaseInfo.Valid then
                  TUtils.LogWarning('Plugin ' + Args.GoalString + ' did not declare a valid phase, running without dependencies');
                Command := TPluginCommand.Create(Config, Args.ProfileIds,
                  PluginPath, Args.GoalString, PhaseInfo.AfterGoal, Registry,
                  Args.SelectedModule);
              end
              else
                // Fall through to single-module behavior
                Command := nil;
            end;
          end;
        except
        on E: EProjectConfigError do
        begin
          TUtils.LogError('Multi-module project discovery failed: ' + E.Message);
          Result := 1;
          Exit;
        end;
        on E: Exception do
        begin
          TUtils.LogError('Error discovering modules: ' + E.Message);
          Result := 1;
          Exit;
        end;
        end;
      end;

      // If not multi-module or unsupported multi-module goal, use single-module commands
      if Command = nil then
      begin
        case Args.Goal of
          bgClean:
            Command := TCleanCommand.Create(Config, Args.ProfileIds);

          bgProcessResources:
            Command := TProcessResourcesCommand.Create(Config, Config.ResourcesConfig, Config.BuildConfig.OutputDirectory);

          bgCheck:
            Command := TCheckCommand.Create(Config, Args.ProfileIds);

          bgCompile:
            Command := TCompileCommand.Create(Config, Args.ProfileIds);

          bgProcessTestResources:
            Command := TProcessTestResourcesCommand.Create(Config, Config.TestResourcesConfig, Config.BuildConfig.OutputDirectory);

          bgTestCompile:
            Command := TTestCompileCommand.Create(Config, Args.ProfileIds);

          bgTest:
            Command := TTestCommand.Create(Config, Args.ProfileIds);

          bgPackage:
            Command := TPackageCommand.Create(Config, Args.ProfileIds);

          bgSourcePackage:
            Command := TSourcePackageCommand.Create(Config, Args.ProfileIds);

          bgInstall:
            Command := TInstallCommand.Create(Config, Args.ProfileIds);

          bgDependencyTree:
            Command := TDependencyTreeCommand.Create(Config, Args.ProfileIds);

          bgResolve:
            Command := TResolveCommand.Create(Config, Args.ProfileIds);

          bgInit:
          begin
            Command := TInitCommand.Create(Config, Args.ProfileIds);
            TInitCommand(Command).CompilerChosen :=
              (Args.CompilerExecutable <> '') or (EnvCompiler <> '');
          end;

          bgPublish:
          begin
            Command := TPublishCommand.Create(Config, Args.ProfileIds,
              Args.ArchiveUrl, Args.RegistryId, Args.DryRun);
            TPublishCommand(Command).Sha256Override := Args.Sha256Override;
          end;

          else
          begin
            // Not a built-in goal — try plugin resolution
            PluginPath := TPluginDiscovery.DiscoverPlugin(Args.GoalString);
            if PluginPath = '' then
            begin
              TUtils.LogError('Unknown goal: ' + Args.GoalString);
              Result := 1;
              Exit;
            end;

            PhaseInfo := TPluginDiscovery.QueryPluginPhase(PluginPath);
            if not PhaseInfo.Valid then
              TUtils.LogWarning('Plugin ' + Args.GoalString + ' did not declare a valid phase, running without dependencies');

            Command := TPluginCommand.Create(Config, Args.ProfileIds,
              PluginPath, Args.GoalString, PhaseInfo.AfterGoal);
          end;
        end;
      end;

      // Execute command
      if Assigned(Command) then
      begin
        try
          Command.Verbose := Args.Verbose;
          if Command is TReactorCommand then
            ConfigureReactor(TReactorCommand(Command));
          // A parallel build's child runs its one module without the
          // executor's 'Executing goal: reactor-...' line (a reactor has no
          // goals to run first)
          if Args.ReactorChild and (Command is TReactorCommand) then
            Result := Command.Execute()
          else
            Result := Executor.Execute(Command);
        finally
          Command.Free();
        end;
        // An unknown profile is only a warning, which scrolls away among the
        // compiler output (GH #19): repeat each one where it will be seen
        TUtils.LogUnknownProfiles();
      end;

    finally
      if Registry <> nil then
        Registry.Free();
      Executor.Free();
    end;

  finally
    Args.ProfileIds := nil;  // not Free(): BUG-20261128-record-field-free-offset
    Config.Free();
  end;
end;

begin
  Halt(RunPasBuild());
end.
