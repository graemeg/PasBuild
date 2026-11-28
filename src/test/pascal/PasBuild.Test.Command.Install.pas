{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Command.Install;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.Types, PasBuild.Repository, PasBuild.Compiler.Blaise;

type
  { A Blaise backend whose version does not depend on a Blaise binary. }
  TFakeBlaiseBackend = class(TBlaiseBackend)
  public
    function GetVersion: string; override;
  end;

  { Installing a module built with a compiler that may rebuild its
    dependencies from source (Blaise): the artifact holds the module's
    source tree, with any compiled objects as a head start. }
  TTestInstallSourceArtifact = class(TTestCase)
  private
    FRoot: string;
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
    FRepo: TLocalRepository;
    FTargetId: string;
    procedure WriteFile(const APath, AText: string);
    procedure RemoveTree(const ADir: string);
    function ArtifactFile(const ARelative: string): string;
    function RunInstall: Int;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInstallCopiesTheSourceTreeAndObjects;
    procedure TestInstallWithoutCachedObjectsSucceeds;
    procedure TestReinstallDropsDeletedSources;
    procedure TestInstallWithoutSourcesFails;
    procedure TestInstallOmitsNonLibraryModuleDependency;
  end;

  { Only libraries are installed: an application's units are program
    internals and nothing can depend on them. }
  TTestInstallApplication = class(TTestCase)
  private
    FRoot: string;
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
    FRepo: TLocalRepository;
    FTargetId: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInstallApplicationSucceedsWithoutInstalling;
    procedure TestInstallApplicationHasNoCompileDependency;
    procedure TestReactorInstallSkipsApplicationModules;
  end;

implementation

uses
  PasBuild.Test.Files,
  PasBuild.Utils, PasBuild.Compiler.FPC, PasBuild.Command,
  PasBuild.Command.Install, PasBuild.Command.Reactor;

const
  ArtifactName = 'pasbuild-test-blaise-install';
  ArtifactVersion = '1.0.0';

function TFakeBlaiseBackend.GetVersion: string;
begin
  Result := '9.9.9-test';
end;

procedure TTestInstallSourceArtifact.WriteFile(const APath, AText: string);
var
  L: TStringList;
begin
  ForceDirectories(ExtractFileDir(APath));
  L := TStringList.Create();
  try
    L.Text := AText;
    L.SaveToFile(APath);
  finally
    L.Free();
  end;
end;

procedure TTestInstallSourceArtifact.RemoveTree(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

function TTestInstallSourceArtifact.ArtifactFile(const ARelative: string): string;
begin
  Result := FRepo.GetArtifactPath(ArtifactName, ArtifactVersion, FTargetId) +
    DirectorySeparator + ARelative;
end;

function TTestInstallSourceArtifact.RunInstall: Int;
var
  Cmd: TInstallCommand;
begin
  Cmd := TInstallCommand.Create(FConfig, FProfileIds);
  try
    Result := Cmd.Execute();
  finally
    Cmd.Free();
  end;
end;

procedure TTestInstallSourceArtifact.SetUp;
begin
  TUtils.SetCompilerBackend(TFakeBlaiseBackend.Create('blaise'));
  FTargetId := TUtils.GetTargetQuadruplet();
  FRepo := TLocalRepository.Create();
  FRoot := IncludeTrailingPathDelimiter(GetTempDir()) + 'pasbuild-install-test';
  RemoveTree(FRoot);
  WriteFile(FRoot + '/src/main/pascal/lib.core.pas', 'unit lib.core;');
  WriteFile(FRoot + '/src/main/pascal/gui/lib.gui.pas', 'unit lib.gui;');
  WriteFile(FRoot + '/src/main/pascal/gui/shader.txt', 'embedded by lib.gui');
  WriteFile(FRoot + '/target/units/lib.core.o', 'object');
  FConfig := TProjectConfig.Create();
  FConfig.Name := ArtifactName;
  FConfig.Version := ArtifactVersion;
  FConfig.BuildConfig.ProjectType := ptLibrary;
  FConfig.BuildConfig.SourceDirectory := FRoot + '/src/main/pascal';
  FConfig.BuildConfig.OutputDirectory := FRoot + '/target';
  FProfileIds := TStringList.Create();
end;

procedure TTestInstallSourceArtifact.TearDown;
begin
  RemoveTree(FRepo.GetArtifactPath(ArtifactName, ArtifactVersion, FTargetId));
  RemoveDir(TLocalRepository.GetDefaultRoot() + DirectorySeparator + ArtifactName +
    DirectorySeparator + ArtifactVersion);
  RemoveDir(TLocalRepository.GetDefaultRoot() + DirectorySeparator + ArtifactName);
  RemoveTree(FRoot);
  FProfileIds.Free();
  FConfig.Free();
  FRepo.Free();
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
end;

procedure TTestInstallSourceArtifact.TestInstallCopiesTheSourceTreeAndObjects;
begin
  AssertEquals('install succeeds', 0, RunInstall());
  AssertTrue('unit', FileExists(ArtifactFile('src/lib.core.pas')));
  AssertTrue('unit in a subdirectory', FileExists(ArtifactFile('src/gui/lib.gui.pas')));
  AssertTrue('embedded file beside its unit', FileExists(ArtifactFile('src/gui/shader.txt')));
  AssertTrue('cached object', FileExists(ArtifactFile('units/lib.core.o')));
  AssertTrue('metadata', FileExists(ArtifactFile('metadata.xml')));
  AssertEquals('sources path', ArtifactFile('src'),
    FRepo.GetSourcesPath(ArtifactName, ArtifactVersion, FTargetId));
end;

{ --no-incremental builds leave no objects; the sources are the artifact. }
procedure TTestInstallSourceArtifact.TestInstallWithoutCachedObjectsSucceeds;
begin
  DeleteFile(FRoot + '/target/units/lib.core.o');
  AssertEquals('install succeeds', 0, RunInstall());
  AssertTrue('unit', FileExists(ArtifactFile('src/lib.core.pas')));
end;

procedure TTestInstallSourceArtifact.TestReinstallDropsDeletedSources;
begin
  AssertEquals(0, RunInstall());
  DeleteFile(FRoot + '/src/main/pascal/gui/lib.gui.pas');
  AssertEquals(0, RunInstall());
  AssertFalse('deleted unit gone from the artifact', FileExists(ArtifactFile('src/gui/lib.gui.pas')));
  AssertTrue('remaining unit kept', FileExists(ArtifactFile('src/lib.core.pas')));
end;

procedure TTestInstallSourceArtifact.TestInstallWithoutSourcesFails;
begin
  RemoveTree(FRoot + '/src');
  AssertEquals('nothing to install', 1, RunInstall());
end;

{ A module dependency on an application sibling (e.g. a code-generation
  tool) only orders the reactor build. Applications are never installed,
  so recording one in the metadata would leave every consumer of this
  library with a dependency it can never resolve. }
procedure TTestInstallSourceArtifact.TestInstallOmitsNonLibraryModuleDependency;
var
  Registry: TModuleRegistry;
  Cmd: TInstallCommand;
  Metadata: TArtifactMetadata;

  procedure AddModule(const AName: string; AType: TProjectType);
  var
    Module: TModuleInfo;
  begin
    Module := TModuleInfo.Create();
    Module.Name := AName;
    Module.Path := FRoot + '/' + AName;
    Module.Config := TProjectConfig.Create();
    Module.Config.Name := AName;
    Module.Config.Version := '3.1.0';
    Module.Config.BuildConfig.ProjectType := AType;
    Registry.RegisterModule(Module);
  end;

begin
  Registry := TModuleRegistry.Create();
  try
    AddModule('some-tool', ptApplication);
    AddModule('lib-core', ptLibrary);
    FConfig.ModuleDependencies.Add('some-tool');
    FConfig.ModuleDependencies.Add('lib-core');

    Cmd := TInstallCommand.Create(FConfig, FProfileIds);
    try
      Cmd.ModuleRegistry := Registry;
      AssertEquals('install succeeds', 0, Cmd.Execute());
    finally
      Cmd.Free();
    end;
  finally
    Registry.Free();
  end;

  Metadata := FRepo.ReadMetadata(ArtifactName, ArtifactVersion, FTargetId);
  try
    AssertEquals('only the library sibling is a dependency', 1,
      Length(Metadata.Dependencies));
    AssertEquals('library sibling name', 'lib-core', Metadata.Dependencies[0].Name);
    AssertEquals('library sibling version', '3.1.0', Metadata.Dependencies[0].Version);
  finally
    Metadata.Free();
  end;
end;

{ TTestInstallApplication }

const
  AppArtifactName = 'pasbuild-test-app-install';

procedure TTestInstallApplication.SetUp;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  FTargetId := TUtils.GetTargetQuadruplet();
  FRepo := TLocalRepository.Create();
  FRoot := IncludeTrailingPathDelimiter(GetTempDir()) + 'pasbuild-install-app-test';
  ForceDirectories(FRoot + '/target/units');
  FConfig := TProjectConfig.Create();
  FConfig.Name := AppArtifactName;
  FConfig.Version := ArtifactVersion;
  FConfig.BuildConfig.ProjectType := ptApplication;
  FConfig.BuildConfig.SourceDirectory := FRoot + '/src/main/pascal';
  FConfig.BuildConfig.OutputDirectory := FRoot + '/target';
  FProfileIds := TStringList.Create();
end;

procedure TTestInstallApplication.TearDown;
begin
  RemoveDir(FRoot + '/target/units');
  RemoveDir(FRoot + '/target');
  RemoveDir(FRoot);
  FProfileIds.Free();
  FConfig.Free();
  FRepo.Free();
end;

procedure TTestInstallApplication.TestInstallApplicationSucceedsWithoutInstalling;
var
  Cmd: TInstallCommand;
begin
  Cmd := TInstallCommand.Create(FConfig, FProfileIds);
  try
    AssertEquals('install of an application is not an error', 0, Cmd.Execute());
  finally
    Cmd.Free();
  end;
  AssertFalse('nothing written to the repository',
    DirectoryExists(TLocalRepository.GetDefaultRoot() + DirectorySeparator + AppArtifactName));
end;

procedure TTestInstallApplication.TestInstallApplicationHasNoCompileDependency;
var
  Cmd: TInstallCommand;
  Deps: TBuildCommandList;
begin
  Cmd := TInstallCommand.Create(FConfig, FProfileIds);
  try
    Deps := Cmd.GetDependencies();
    try
      AssertEquals('no compile step for a skipped install', 0, Deps.Count);
    finally
      Deps.Free();
    end;
  finally
    Cmd.Free();
  end;
end;

{ The module points at a directory with no sources: building it would fail,
  so success proves the reactor never tried. }
procedure TTestInstallApplication.TestReactorInstallSkipsApplicationModules;
var
  Registry: TModuleRegistry;
  Module: TModuleInfo;
  Reactor: TReactorCommand;
  OriginalDir: string;
begin
  OriginalDir := GetCurrentDir();
  Registry := TModuleRegistry.Create();
  try
    Module := TModuleInfo.Create();
    Module.Name := AppArtifactName;
    Module.Path := FRoot;
    Module.Config := FConfig;
    FConfig := nil;  { owned by the module now }
    Registry.RegisterModule(Module);

    Reactor := TReactorCommand.Create(Module.Config, FProfileIds, Registry, 'install');
    try
      AssertEquals('reactor install succeeds', 0, Reactor.Execute());
      AssertEquals('no module built', 0, Reactor.ModulesBuilt);
      AssertEquals('application module skipped', 1, Reactor.ModulesSkipped);
      AssertEquals('no module failed', 0, Reactor.ModulesFailed);
    finally
      Reactor.Free();
    end;
  finally
    Registry.Free();
    SetCurrentDir(OriginalDir);
  end;
end;

initialization
  RegisterTest(TTestInstallSourceArtifact);
  RegisterTest(TTestInstallApplication);

end.
