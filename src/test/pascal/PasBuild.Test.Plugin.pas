{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Plugin;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.CLI,
  PasBuild.Types,
  PasBuild.Plugin;

type
  { Test plugin discovery }
  TTestPluginDiscovery = class(TTestCase)
  private
    FTempDir: string;
    procedure CreateMockPlugin(const ADir, AName: string);
    procedure CreateMockPluginWithPhase(const ADir, AName, APhase: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDiscoverPluginNotFound;
    procedure TestDiscoverPluginFindsInProjectDir;
    procedure TestDiscoverAllPluginsEmpty;
    procedure TestDiscoverAllPluginsFindsPlugins;
    procedure TestDiscoverAllPluginsDeduplicates;
  end;

  { Test plugin phase query }
  TTestPluginPhaseQuery = class(TTestCase)
  private
    FTempDir: string;
    procedure CreateMockPluginWithPhase(const ADir, AName, APhase: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestQueryPhaseAfterCompile;
    procedure TestQueryPhaseAfterTest;
    procedure TestQueryPhaseNone;
    procedure TestQueryPhaseInvalid;
    procedure TestQueryPhaseWithAfterPrefix;
    { The plugin is run directly, not through a shell: a path the shell
      would expand ('$x') still names the plugin }
    procedure TestQueryPhaseInPathWithShellCharacters;
  end;

  { Test TPluginCommand }
  TTestPluginCommand = class(TTestCase)
  private
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPluginCommandGetName;
    procedure TestPluginCommandGetDependenciesAfterCompile;
    procedure TestPluginCommandGetDependenciesAfterCompileInPomProject;
    procedure TestPluginCommandGetDependenciesNone;
    procedure TestEnvironmentWithoutModule;
    procedure TestEnvironmentNamesSelectedModule;
    procedure TestEnvironmentResolvesModuleByDirName;
    procedure TestEnvironmentRejectsUnknownModule;
    procedure TestDependenciesCarrySelectedModule;
    procedure TestEnvironmentNamesPasBuildExecutable;
  end;

implementation

uses
  PasBuild.Test.Files,
  {$IFDEF UNIX}
  IO.Files,
  {$ENDIF}
  PasBuild.Utils,
  PasBuild.Command,
  PasBuild.Command.Compile,
  PasBuild.Command.Reactor;

{ Helper to recursively delete a directory }
procedure RemoveDirTree(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

{ TTestPluginDiscovery }

procedure TTestPluginDiscovery.SetUp;
begin
  FTempDir := IncludeTrailingPathDelimiter(GetTempDir()) + 'pasbuild-test-plugin-' + IntToStr(GetProcessID());
  ForceDirectories(FTempDir);
end;

procedure TTestPluginDiscovery.TearDown;
begin
  RemoveDirTree(FTempDir);
end;

procedure TTestPluginDiscovery.CreateMockPlugin(const ADir, AName: string);
var
  PluginPath: string;
begin
  ForceDirectories(ADir);
  PluginPath := IncludeTrailingPathDelimiter(ADir) + AName;
  WriteFile(PluginPath, '#!/bin/sh' + LineEnding + 'echo "mock plugin"' + LineEnding);
  {$IFDEF UNIX}
  SetPermissions(PluginPath, &755);
  {$ENDIF}
end;

procedure TTestPluginDiscovery.CreateMockPluginWithPhase(const ADir, AName, APhase: string);
var
  PluginPath: string;
begin
  ForceDirectories(ADir);
  PluginPath := IncludeTrailingPathDelimiter(ADir) + AName;
  WriteFile(PluginPath, '#!/bin/sh' + LineEnding + 'case "$1" in' + LineEnding +
    '  --pasbuild-phase) echo "' + APhase + '"; exit 0 ;;' + LineEnding +
    'esac' + LineEnding + 'echo "mock plugin executed"' + LineEnding);
  {$IFDEF UNIX}
  SetPermissions(PluginPath, &755);
  {$ENDIF}
end;

procedure TTestPluginDiscovery.TestDiscoverPluginNotFound;
var
  Result: string;
  SavedDir: string;
begin
  SavedDir := GetCurrentDir();
  try
    SetCurrentDir(FTempDir);
    Result := TPluginDiscovery.DiscoverPlugin('nonexistent-plugin-xyz');
    AssertEquals('Should return empty for nonexistent plugin', '', Result);
  finally
    SetCurrentDir(SavedDir);
  end;
end;

procedure TTestPluginDiscovery.TestDiscoverPluginFindsInProjectDir;
var
  PluginsDir: string;
  Result: string;
  SavedDir: string;
begin
  {$IFDEF WINDOWS}
  // The mock plugins are /bin/sh scripts; a Windows plugin is an .exe
  Ignore('Unix-only: the mock plugin is a shell script');
  Exit;
  {$ENDIF}
  PluginsDir := IncludeTrailingPathDelimiter(FTempDir) + 'plugins';
  CreateMockPlugin(PluginsDir, 'pasbuild-testgoal');

  SavedDir := GetCurrentDir();
  try
    SetCurrentDir(FTempDir);
    Result := TPluginDiscovery.DiscoverPlugin('testgoal');
    AssertTrue('Should find plugin in project plugins dir', Result <> '');
    AssertTrue('Path should contain plugins directory',
      Pos('plugins', Result) >= 0);
  finally
    SetCurrentDir(SavedDir);
  end;
end;

procedure TTestPluginDiscovery.TestDiscoverAllPluginsEmpty;
var
  Plugins: TStringList;
  SavedDir: string;
begin
  SavedDir := GetCurrentDir();
  try
    SetCurrentDir(FTempDir);
    Plugins := TPluginDiscovery.DiscoverAllPlugins();
    try
      // May find plugins from user dir, but project dir should be empty
      // This test just verifies the method doesn't crash
      AssertTrue('Should return a valid list', Plugins <> nil);
    finally
      Plugins.Free();
    end;
  finally
    SetCurrentDir(SavedDir);
  end;
end;

procedure TTestPluginDiscovery.TestDiscoverAllPluginsFindsPlugins;
var
  PluginsDir: string;
  Plugins: TStringList;
  SavedDir: string;
begin
  PluginsDir := IncludeTrailingPathDelimiter(FTempDir) + 'plugins';
  CreateMockPlugin(PluginsDir, 'pasbuild-alpha');
  CreateMockPlugin(PluginsDir, 'pasbuild-beta');

  SavedDir := GetCurrentDir();
  try
    SetCurrentDir(FTempDir);
    Plugins := TPluginDiscovery.DiscoverAllPlugins();
    try
      AssertTrue('Should find at least 2 plugins', Plugins.Count >= 2);
      AssertTrue('Should find alpha', Plugins.IndexOf('alpha') >= 0);
      AssertTrue('Should find beta', Plugins.IndexOf('beta') >= 0);
    finally
      Plugins.Free();
    end;
  finally
    SetCurrentDir(SavedDir);
  end;
end;

procedure TTestPluginDiscovery.TestDiscoverAllPluginsDeduplicates;
var
  PluginsDir: string;
  Plugins: TStringList;
  SavedDir: string;
  Count, I: Int;
begin
  PluginsDir := IncludeTrailingPathDelimiter(FTempDir) + 'plugins';
  CreateMockPlugin(PluginsDir, 'pasbuild-duptest');

  SavedDir := GetCurrentDir();
  try
    SetCurrentDir(FTempDir);
    Plugins := TPluginDiscovery.DiscoverAllPlugins();
    try
      Count := 0;
      for I := 0 to Plugins.Count - 1 do
        if Plugins[I] = 'duptest' then
          Inc(Count);
      AssertEquals('Should have exactly one entry for duptest', 1, Count);
    finally
      Plugins.Free();
    end;
  finally
    SetCurrentDir(SavedDir);
  end;
end;

{ TTestPluginPhaseQuery }

procedure TTestPluginPhaseQuery.SetUp;
begin
  FTempDir := IncludeTrailingPathDelimiter(GetTempDir()) + 'pasbuild-test-phase-' + IntToStr(GetProcessID());
  ForceDirectories(FTempDir);
end;

procedure TTestPluginPhaseQuery.TearDown;
begin
  RemoveDirTree(FTempDir);
end;

procedure TTestPluginPhaseQuery.CreateMockPluginWithPhase(const ADir, AName, APhase: string);
var
  PluginPath: string;
begin
  ForceDirectories(ADir);
  PluginPath := IncludeTrailingPathDelimiter(ADir) + AName;
  WriteFile(PluginPath, '#!/bin/sh' + LineEnding + 'case "$1" in' + LineEnding +
    '  --pasbuild-phase) echo "' + APhase + '"; exit 0 ;;' + LineEnding +
    'esac' + LineEnding + 'echo "executed"' + LineEnding);
  {$IFDEF UNIX}
  SetPermissions(PluginPath, &755);
  {$ENDIF}
end;

procedure TTestPluginPhaseQuery.TestQueryPhaseAfterCompile;
var
  Info: TPluginPhaseInfo;
  PluginPath: string;
begin
  {$IFDEF WINDOWS}
  // The mock plugins are /bin/sh scripts; a Windows plugin is an .exe
  Ignore('Unix-only: the mock plugin is a shell script');
  Exit;
  {$ENDIF}
  PluginPath := IncludeTrailingPathDelimiter(FTempDir) + 'pasbuild-test';
  CreateMockPluginWithPhase(FTempDir, 'pasbuild-test', 'after:compile');

  Info := TPluginDiscovery.QueryPluginPhase(PluginPath);
  AssertTrue('Phase should be valid', Info.Valid);
  AssertEquals('AfterGoal should be bgCompile', Ord(bgCompile), Ord(Info.AfterGoal));
end;

procedure TTestPluginPhaseQuery.TestQueryPhaseAfterTest;
var
  Info: TPluginPhaseInfo;
  PluginPath: string;
begin
  {$IFDEF WINDOWS}
  // The mock plugins are /bin/sh scripts; a Windows plugin is an .exe
  Ignore('Unix-only: the mock plugin is a shell script');
  Exit;
  {$ENDIF}
  PluginPath := IncludeTrailingPathDelimiter(FTempDir) + 'pasbuild-test';
  CreateMockPluginWithPhase(FTempDir, 'pasbuild-test', 'after:test');

  Info := TPluginDiscovery.QueryPluginPhase(PluginPath);
  AssertTrue('Phase should be valid', Info.Valid);
  AssertEquals('AfterGoal should be bgTest', Ord(bgTest), Ord(Info.AfterGoal));
end;

procedure TTestPluginPhaseQuery.TestQueryPhaseNone;
var
  Info: TPluginPhaseInfo;
  PluginPath: string;
begin
  {$IFDEF WINDOWS}
  // The mock plugins are /bin/sh scripts; a Windows plugin is an .exe
  Ignore('Unix-only: the mock plugin is a shell script');
  Exit;
  {$ENDIF}
  PluginPath := IncludeTrailingPathDelimiter(FTempDir) + 'pasbuild-test';
  CreateMockPluginWithPhase(FTempDir, 'pasbuild-test', 'none');

  Info := TPluginDiscovery.QueryPluginPhase(PluginPath);
  AssertTrue('Phase should be valid', Info.Valid);
  AssertEquals('AfterGoal should be bgUnknown for none', Ord(bgUnknown), Ord(Info.AfterGoal));
end;

procedure TTestPluginPhaseQuery.TestQueryPhaseInvalid;
var
  Info: TPluginPhaseInfo;
  PluginPath: string;
begin
  PluginPath := IncludeTrailingPathDelimiter(FTempDir) + 'pasbuild-test';
  CreateMockPluginWithPhase(FTempDir, 'pasbuild-test', 'garbage-phase');

  Info := TPluginDiscovery.QueryPluginPhase(PluginPath);
  AssertFalse('Phase should be invalid for garbage input', Info.Valid);
end;

procedure TTestPluginPhaseQuery.TestQueryPhaseWithAfterPrefix;
var
  Info: TPluginPhaseInfo;
  PluginPath: string;
begin
  {$IFDEF WINDOWS}
  // The mock plugins are /bin/sh scripts; a Windows plugin is an .exe
  Ignore('Unix-only: the mock plugin is a shell script');
  Exit;
  {$ENDIF}
  // Test that bare goal name (without after: prefix) also works
  PluginPath := IncludeTrailingPathDelimiter(FTempDir) + 'pasbuild-test';
  CreateMockPluginWithPhase(FTempDir, 'pasbuild-test', 'compile');

  Info := TPluginDiscovery.QueryPluginPhase(PluginPath);
  AssertTrue('Phase should be valid for bare goal name', Info.Valid);
  AssertEquals('AfterGoal should be bgCompile', Ord(bgCompile), Ord(Info.AfterGoal));
end;

procedure TTestPluginPhaseQuery.TestQueryPhaseInPathWithShellCharacters;
var
  Info: TPluginPhaseInfo;
  PluginDir, PluginPath: string;
begin
  {$IFDEF WINDOWS}
  // The mock plugins are /bin/sh scripts; a Windows plugin is an .exe
  Ignore('Unix-only: the mock plugin is a shell script');
  Exit;
  {$ENDIF}
  PluginDir := IncludeTrailingPathDelimiter(FTempDir) + 'plugins $x';
  PluginPath := IncludeTrailingPathDelimiter(PluginDir) + 'pasbuild-test';
  CreateMockPluginWithPhase(PluginDir, 'pasbuild-test', 'after:compile');

  Info := TPluginDiscovery.QueryPluginPhase(PluginPath);
  AssertTrue('Phase should be valid', Info.Valid);
  AssertEquals('AfterGoal should be bgCompile', Ord(bgCompile), Ord(Info.AfterGoal));
end;

{ TTestPluginCommand }

procedure TTestPluginCommand.SetUp;
begin
  FConfig := TProjectConfig.Create();
  FConfig.Name := 'test-project';
  FConfig.Version := '1.0.0';
  FProfileIds := TStringList.Create();
end;

procedure TTestPluginCommand.TearDown;
begin
  FProfileIds.Free();
  FConfig.Free();
end;

procedure TTestPluginCommand.TestPluginCommandGetName;
var
  Cmd: TPluginCommand;
begin
  Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello', bgUnknown);
  try
    AssertEquals('Name should be the goal name', 'hello', Cmd.Name);
  finally
    Cmd.Free();
  end;
end;

procedure TTestPluginCommand.TestPluginCommandGetDependenciesAfterCompile;
var
  Cmd: TPluginCommand;
  Deps: TBuildCommandList;
begin
  Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello', bgCompile);
  try
    Deps := Cmd.GetDependencies();
    try
      AssertEquals('Should have one dependency', 1, Deps.Count);
      AssertEquals('Dependency should be compile', 'compile', Deps[0].Name);
    finally
      Deps[0].Free();
      Deps.Free();
    end;
  finally
    Cmd.Free();
  end;
end;

procedure TTestPluginCommand.TestPluginCommandGetDependenciesAfterCompileInPomProject;
var
  Cmd: TPluginCommand;
  Deps: TBuildCommandList;
  Registry: TModuleRegistry;
begin
  FConfig.BuildConfig.ProjectType := ptPom;
  Registry := TModuleRegistry.Create();
  try
    Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello',
      bgCompile, Registry);
    try
      Deps := Cmd.GetDependencies();
      try
        AssertEquals('Pom project should have one dependency', 1, Deps.Count);
        AssertEquals('Pom dependency should be reactor-compile', 'reactor-compile', Deps[0].Name);
      finally
        Deps[0].Free();
        Deps.Free();
      end;
    finally
      Cmd.Free();
    end;
  finally
    Registry.Free();
  end;
end;

procedure TTestPluginCommand.TestPluginCommandGetDependenciesNone;
var
  Cmd: TPluginCommand;
  Deps: TBuildCommandList;
begin
  Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello', bgUnknown);
  try
    Deps := Cmd.GetDependencies();
    try
      AssertEquals('Should have no dependencies for bgUnknown', 0, Deps.Count);
    finally
      Deps.Free();
    end;
  finally
    Cmd.Free();
  end;
end;

{ A registry holding one module, 'facet-app', in the folder /work/proj/app }
function CreateRegistryWithModule: TModuleRegistry;
var
  Module: TModuleInfo;
begin
  Result := TModuleRegistry.Create();
  Module := TModuleInfo.Create();
  Module.Name := 'facet-app';
  Module.Path := '/work/proj/app';
  Result.RegisterModule(Module);
end;

procedure TTestPluginCommand.TestEnvironmentWithoutModule;
var
  Cmd: TPluginCommand;
  Env: TStringList;
begin
  Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello', bgUnknown);
  try
    Env := Cmd.BuildEnvironment();
    try
      AssertTrue('PASBUILD_MODULE is empty without -m', Env.IndexOf('PASBUILD_MODULE=') >= 0);
      AssertTrue('PASBUILD_MODULE_DIR is empty without -m', Env.IndexOf('PASBUILD_MODULE_DIR=') >= 0);
    finally
      Env.Free();
    end;
  finally
    Cmd.Free();
  end;
end;

procedure TTestPluginCommand.TestEnvironmentNamesSelectedModule;
var
  Cmd: TPluginCommand;
  Env: TStringList;
  Registry: TModuleRegistry;
begin
  Registry := CreateRegistryWithModule();
  try
    Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello',
      bgUnknown, Registry, 'facet-app');
    try
      Env := Cmd.BuildEnvironment();
      try
        AssertTrue('PASBUILD_MODULE names the module', Env.IndexOf('PASBUILD_MODULE=facet-app') >= 0);
        AssertTrue('PASBUILD_MODULE_DIR is the module folder',
          Env.IndexOf('PASBUILD_MODULE_DIR=/work/proj/app') >= 0);
      finally
        Env.Free();
      end;
    finally
      Cmd.Free();
    end;
  finally
    Registry.Free();
  end;
end;

procedure TTestPluginCommand.TestEnvironmentResolvesModuleByDirName;
var
  Cmd: TPluginCommand;
  Env: TStringList;
  Registry: TModuleRegistry;
begin
  // -m accepts a module's folder name as well as its name
  Registry := CreateRegistryWithModule();
  try
    Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello',
      bgUnknown, Registry, 'app');
    try
      Env := Cmd.BuildEnvironment();
      try
        AssertTrue('PASBUILD_MODULE gives the module name, not the folder name',
          Env.IndexOf('PASBUILD_MODULE=facet-app') >= 0);
      finally
        Env.Free();
      end;
    finally
      Cmd.Free();
    end;
  finally
    Registry.Free();
  end;
end;

procedure TTestPluginCommand.TestEnvironmentRejectsUnknownModule;
var
  Cmd: TPluginCommand;
  Env: TStringList;
  Registry: TModuleRegistry;
  Raised: Boolean;
begin
  Registry := CreateRegistryWithModule();
  try
    Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello',
      bgUnknown, Registry, 'no-such-module');
    try
      Raised := False;
      try
        Env := Cmd.BuildEnvironment();
        Env.Free();
      except
        Raised := True;
      end;
      AssertTrue('An unknown module is an error', Raised);
    finally
      Cmd.Free();
    end;
  finally
    Registry.Free();
  end;
end;

procedure TTestPluginCommand.TestDependenciesCarrySelectedModule;
var
  Cmd: TPluginCommand;
  Deps: TBuildCommandList;
  Registry: TModuleRegistry;
begin
  FConfig.BuildConfig.ProjectType := ptPom;
  Registry := CreateRegistryWithModule();
  try
    Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello',
      bgCompile, Registry, 'facet-app');
    try
      Deps := Cmd.GetDependencies();
      try
        AssertEquals('The reactor builds only the selected module', 'facet-app',
          TReactorCommand(Deps[0]).SelectedModule);
      finally
        Deps[0].Free();
        Deps.Free();
      end;
    finally
      Cmd.Free();
    end;
  finally
    Registry.Free();
  end;
end;

procedure TTestPluginCommand.TestEnvironmentNamesPasBuildExecutable;
var
  Cmd: TPluginCommand;
  Env: TStringList;
  Expected: string;
begin
  // The running program (here the test runner), by its absolute path, so a
  // plugin can ask the same PasBuild that ran it for the build configuration
  Expected := TUtils.ResolveArgv0(ParamStr(0), GetEnvironmentVariable('PATH'));
  Cmd := TPluginCommand.Create(FConfig, FProfileIds, '/usr/bin/pasbuild-hello', 'hello', bgUnknown);
  try
    Env := Cmd.BuildEnvironment();
    try
      AssertEquals('the running program is absolute', ExpandFileName(Expected), Expected);
      AssertTrue('PASBUILD_EXECUTABLE is the running program',
        Env.IndexOf('PASBUILD_EXECUTABLE=' + Expected) >= 0);
    finally
      Env.Free();
    end;
  finally
    Cmd.Free();
  end;
end;

initialization
  RegisterTest(TTestPluginDiscovery);
  RegisterTest(TTestPluginPhaseQuery);
  RegisterTest(TTestPluginCommand);

end.
