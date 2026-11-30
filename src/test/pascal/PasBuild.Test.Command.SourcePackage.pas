{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Command.SourcePackage;

interface

uses
  StrUtils,
  Classes, SysUtils, blaise.testing;

type
  { Tests for the aggregated source-package command, focusing on how a
    module's configured <sourceDirectory> is honoured when collecting
    sources into the archive. }
  TTestAggregatedSourcePackage = class(TTestCase)
  private
    FTempRoot: string;          // aggregator project root
    FPrevDir: string;           // CWD to restore in TearDown
    procedure WriteTextFile(const APath, AContent: string);
    function ArchiveEntries(const AArchiveName: string): TStringList;
    function RunForModule(const ASelectedModule: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { Module root layout: <sourceDirectory>.</sourceDirectory> }
    procedure TestFlatRootModuleIncludesSources;
    procedure TestFlatRootModuleSourceIsFlatUnderModuleDir;
    procedure TestFlatRootModuleExcludesTargetDir;
    { Standard layout: <sourceDirectory>src/main/pascal</sourceDirectory> }
    procedure TestStandardLayoutModuleIncludesSources;
    procedure TestStandardLayoutPreservesSourceDirectory;
  end;

  { source-package for one module of a multi-module project
    (TSourcePackageCommand.CreateForModule, as for pasbuild source-package
    -m <module>): the same stand-alone archive publish makes, which builds
    without the rest of the project, and carries the project's licence. }
  TTestModuleSourcePackage = class(TTestCase)
  private
    FTempRoot: string;
    FPrevDir: string;
    procedure WriteTextFile(const APath, AContent: string);
    function ArchiveEntries(const AArchiveName: string): TStringList;
    { Package AModule; returns its archive's path. }
    function Package(const AModule: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestArchiveHoldsOnlyTheModule;
    procedure TestArchivedProjectXmlIsStandalone;
    procedure TestArchiveCarriesTheProjectLicenceAndNotice;
    procedure TestModuleLicenceIsPreferred;
    procedure TestUnknownModuleRaises;
  end;

implementation

uses
  PasBuild.Test.Files,
  Compression.Zip,
  PasBuild.Types,
  PasBuild.Config,
  PasBuild.ModuleDiscovery,
  PasBuild.Remote.Builder,
  PasBuild.Command.SourcePackage,
  PasBuild.Command.AggregatedSourcePackage;

procedure DeleteDirRecursive(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

{ TTestAggregatedSourcePackage }

procedure TTestAggregatedSourcePackage.WriteTextFile(const APath, AContent: string);
var
begin
  ForceDirectories(ExtractFileDir(APath));
  WriteFile(APath, AContent);
end;

procedure TTestAggregatedSourcePackage.SetUp;
var
  S: string;
begin
  FPrevDir := GetCurrentDir();
  FTempRoot := IncludeTrailingPathDelimiter(GetTempDir())
    + 'pasbuild_test_srcpkg_' + IntToStr(GetProcessID());
  ForceDirectories(FTempRoot);

  // Aggregator project.xml (read relative to CWD by the command)
  WriteTextFile(FTempRoot + DirectorySeparator + 'project.xml',
    '<project>' + LineEnding +
    '  <name>agg</name>' + LineEnding +
    '  <version>9.9.0</version>' + LineEnding +
    '  <packaging>pom</packaging>' + LineEnding +
    '</project>');

  // Module A: sources directly in the module root (<sourceDirectory>.)
  S := FTempRoot + DirectorySeparator + 'mod-flat';
  WriteTextFile(S + DirectorySeparator + 'project.xml', '<project><name>mod-flat</name></project>');
  WriteTextFile(S + DirectorySeparator + 'main.pas', 'unit main; // flat-root source');
  WriteTextFile(S + DirectorySeparator + 'helper.pas', 'unit helper;');
  // Build output that must NOT be bundled
  WriteTextFile(S + DirectorySeparator + 'target' + DirectorySeparator + 'stale-src.zip', 'GARBAGE');

  // Module B: standard layout src/main/pascal
  S := FTempRoot + DirectorySeparator + 'mod-std';
  WriteTextFile(S + DirectorySeparator + 'project.xml', '<project><name>mod-std</name></project>');
  WriteTextFile(S + DirectorySeparator + 'src' + DirectorySeparator + 'main' + DirectorySeparator + 'pascal'
    + DirectorySeparator + 'Foo.pas', 'unit Foo;');

  SetCurrentDir(FTempRoot);
end;

procedure TTestAggregatedSourcePackage.TearDown;
begin
  SetCurrentDir(FPrevDir);
  if DirectoryExists(FTempRoot) then
    DeleteDirRecursive(FTempRoot);
end;

function TTestAggregatedSourcePackage.ArchiveEntries(const AArchiveName: string): TStringList;
var
  Unzip: TZipReader;
  I: Int;
begin
  Result := TStringList.Create();
  Unzip := TZipReader.Create(AArchiveName);
  // Normalise to forward slashes so assertions are platform-independent
  for I := 0 to Unzip.Count - 1 do
    Result.Add(ReplaceAll(Unzip.Entries[I].Name, '\', '/'));
  Unzip.Close();
end;

{ Builds a registry mirroring the temp project tree, runs the command for the
  selected module, and returns the generated archive path. }
function TTestAggregatedSourcePackage.RunForModule(const ASelectedModule: string): string;
var
  AggConfig: TProjectConfig;
  Registry: TModuleRegistry;
  Profiles: TStringList;
  Cmd: TAggregatedSourcePackageCommand;

  function MakeModule(const AName, ARelPath, ASourceDir: string): TModuleInfo;
  begin
    Result := TModuleInfo.Create();
    Result.Name := AName;
    Result.Path := FTempRoot + DirectorySeparator + ARelPath;
    Result.Config := TProjectConfig.Create();
    Result.Config.Name := AName;
    Result.Config.Version := '9.9.0';
    Result.Config.BuildConfig.SourceDirectory := ASourceDir;
  end;

begin
  AggConfig := TProjectConfig.Create();
  Registry := TModuleRegistry.Create();
  Profiles := TStringList.Create();
  try
    AggConfig.Name := 'agg';
    AggConfig.Version := '9.9.0';
    AggConfig.BuildConfig.OutputDirectory := FTempRoot + DirectorySeparator + 'target';

    Registry.RegisterModule(MakeModule('mod-flat', 'mod-flat', '.'));
    Registry.RegisterModule(MakeModule('mod-std', 'mod-std', 'src/main/pascal'));

    Cmd := TAggregatedSourcePackageCommand.Create(AggConfig, Profiles, Registry,
      ASelectedModule);
    try
      AssertEquals('Command should succeed', 0, Cmd.Execute());
    finally
      Cmd.Free();
    end;

    // Archive for a single selected module lands in that module's target/
    Result := FTempRoot + DirectorySeparator + ASelectedModule + DirectorySeparator + 'target'
      + DirectorySeparator + ASelectedModule + '-9.9.0-src.zip';
  finally
    Profiles.Free();
    Registry.Free();
    AggConfig.Free();
  end;
end;

procedure TTestAggregatedSourcePackage.TestFlatRootModuleIncludesSources;
var
  Archive: string;
  Entries: TStringList;
begin
  Archive := RunForModule('mod-flat');
  Entries := ArchiveEntries(Archive);
  try
    AssertTrue('Flat-root module main.pas must be in the archive',
      Entries.IndexOf('agg-9.9.0/mod-flat/main.pas') >= 0);
    AssertTrue('Flat-root module helper.pas must be in the archive',
      Entries.IndexOf('agg-9.9.0/mod-flat/helper.pas') >= 0);
  finally
    Entries.Free();
  end;
end;

procedure TTestAggregatedSourcePackage.TestFlatRootModuleSourceIsFlatUnderModuleDir;
var
  Archive: string;
  Entries: TStringList;
begin
  Archive := RunForModule('mod-flat');
  Entries := ArchiveEntries(Archive);
  try
    // For <sourceDirectory>. the sources are flat under <module>/, with no
    // spurious src/ segment.
    AssertTrue('No src/ segment should be introduced for flat-root layout',
      Entries.IndexOf('agg-9.9.0/mod-flat/src/main.pas') < 0);
  finally
    Entries.Free();
  end;
end;

procedure TTestAggregatedSourcePackage.TestFlatRootModuleExcludesTargetDir;
var
  Archive: string;
  Entries: TStringList;
  I: Int;
begin
  Archive := RunForModule('mod-flat');
  Entries := ArchiveEntries(Archive);
  try
    for I := 0 to Entries.Count - 1 do
      AssertTrue('Build output under target/ must not be bundled: ' + Entries[I],
        Pos('/target/', '/' + Entries[I]) < 0);
  finally
    Entries.Free();
  end;
end;

procedure TTestAggregatedSourcePackage.TestStandardLayoutModuleIncludesSources;
var
  Archive: string;
  Entries: TStringList;
begin
  Archive := RunForModule('mod-std');
  Entries := ArchiveEntries(Archive);
  try
    AssertTrue('Standard-layout module source must be in the archive',
      Entries.IndexOf('agg-9.9.0/mod-std/src/main/pascal/Foo.pas') >= 0);
  finally
    Entries.Free();
  end;
end;

procedure TTestAggregatedSourcePackage.TestStandardLayoutPreservesSourceDirectory;
var
  Archive: string;
  Entries: TStringList;
begin
  Archive := RunForModule('mod-std');
  Entries := ArchiveEntries(Archive);
  try
    // The configured src/main/pascal layout must be preserved verbatim, not
    // flattened to <module>/Foo.pas.
    AssertTrue('Source must not be flattened away from src/main/pascal',
      Entries.IndexOf('agg-9.9.0/mod-std/Foo.pas') < 0);
  finally
    Entries.Free();
  end;
end;

{ TTestModuleSourcePackage }

procedure TTestModuleSourcePackage.WriteTextFile(const APath, AContent: string);
begin
  ForceDirectories(ExtractFileDir(APath));
  WriteFile(APath, AContent);
end;

procedure TTestModuleSourcePackage.SetUp;
var
  Sep: string;
begin
  Sep := DirectorySeparator;
  FPrevDir := GetCurrentDir();
  FTempRoot := IncludeTrailingPathDelimiter(GetTempDir())
    + 'pasbuild_test_modsrcpkg_' + IntToStr(GetProcessID());
  ForceDirectories(FTempRoot);
  WriteTextFile(FTempRoot + Sep + 'project.xml',
    '<project>' + LineEnding +
    '  <name>suite</name>' + LineEnding +
    '  <version>1.0.0</version>' + LineEnding +
    '  <author>Suite Author</author>' + LineEnding +
    '  <license>Apache-2.0</license>' + LineEnding +
    '  <build><packaging>pom</packaging></build>' + LineEnding +
    '  <modules><module>lib-a</module><module>libs/lib-b</module></modules>' + LineEnding +
    '</project>');
  WriteTextFile(FTempRoot + Sep + 'LICENSE', 'the suite licence');
  WriteTextFile(FTempRoot + Sep + 'NOTICE', 'the suite notice');
  WriteTextFile(FTempRoot + Sep + 'lib-a' + Sep + 'project.xml',
    '<project><name>lib-a</name><build><packaging>library</packaging></build></project>');
  WriteTextFile(FTempRoot + Sep + 'lib-a' + Sep + 'src' + Sep + 'main' + Sep + 'pascal'
    + Sep + 'A.pas', 'unit A; interface implementation end.');
  WriteTextFile(FTempRoot + Sep + 'lib-a' + Sep + 'LICENSE.txt', 'lib-a''s own licence');
  { Two levels down, to show the licence is found above the parent }
  WriteTextFile(FTempRoot + Sep + 'libs' + Sep + 'lib-b' + Sep + 'project.xml',
    '<project><name>lib-b</name><build><packaging>library</packaging></build>' +
    '<moduleDependencies><module>../../lib-a</module></moduleDependencies></project>');
  WriteTextFile(FTempRoot + Sep + 'libs' + Sep + 'lib-b' + Sep + 'src' + Sep + 'main' + Sep
    + 'pascal' + Sep + 'B.pas', 'unit B; interface uses A; implementation end.');
  SetCurrentDir(FTempRoot);
end;

procedure TTestModuleSourcePackage.TearDown;
begin
  SetCurrentDir(FPrevDir);
  if DirectoryExists(FTempRoot) then
    DeleteDirRecursive(FTempRoot);
end;

function TTestModuleSourcePackage.ArchiveEntries(const AArchiveName: string): TStringList;
var
  Unzip: TZipReader;
  I: Int;
begin
  Result := TStringList.Create();
  Unzip := TZipReader.Create(AArchiveName);
  for I := 0 to Unzip.Count - 1 do
    Result.Add(ReplaceAll(Unzip.Entries[I].Name, '\', '/'));
  Unzip.Close();
end;

function TTestModuleSourcePackage.Package(const AModule: string): string;
var
  Registry: TModuleRegistry;
  Cmd: TSourcePackageCommand;
  Module: TModuleInfo;
begin
  Registry := TModuleDiscoverer.DiscoverModules(FTempRoot + DirectorySeparator + 'project.xml');
  Module := Registry.FindModuleByName(AModule);
  Cmd := TSourcePackageCommand.CreateForModule(nil, Registry, AModule);
  try
    AssertEquals('source-package succeeds', 0, Cmd.Execute());
  finally
    Cmd.Free();
  end;
  Result := Module.Path + DirectorySeparator + 'target' + DirectorySeparator
    + AModule + '-1.0.0-src.zip';
  SetCurrentDir(FTempRoot);
end;

procedure TTestModuleSourcePackage.TestArchiveHoldsOnlyTheModule;
var
  Entries: TStringList;
  I: Int;
begin
  Entries := ArchiveEntries(Package('lib-b'));
  try
    AssertTrue('the module''s source, under <module>-<version>/',
      Entries.IndexOf('lib-b-1.0.0/src/main/pascal/B.pas') >= 0);
    AssertTrue('its project.xml', Entries.IndexOf('lib-b-1.0.0/project.xml') >= 0);
    for I := 0 to Entries.Count - 1 do
    begin
      AssertTrue('only lib-b: ' + Entries[I], Pos('lib-b-1.0.0/', Entries[I]) = 0);
      AssertTrue('no sibling sources: ' + Entries[I], Pos('A.pas', Entries[I]) < 0);
    end;
  finally
    Entries.Free();
  end;
end;

procedure TTestModuleSourcePackage.TestArchivedProjectXmlIsStandalone;
var
  ExtractDir: string;
  Loaded: TProjectConfig;
  I: Int;
  Found: Boolean;
begin
  ExtractDir := FTempRoot + DirectorySeparator + 'extract';
  ForceDirectories(ExtractDir);
  TRemoteBuilder.ExtractArchive(Package('lib-b'), ExtractDir);
  { Loading without an aggregator, and without allowing an empty version }
  Loaded := TConfigLoader.LoadProjectXML(ExtractDir + DirectorySeparator + 'lib-b-1.0.0'
    + DirectorySeparator + 'project.xml');
  try
    AssertEquals('version', '1.0.0', Loaded.Version);
    AssertEquals('no module dependencies', 0, Loaded.ModuleDependencies.Count);
    Found := False;
    for I := 0 to Loaded.Dependencies.Count - 1 do
      if (Loaded.Dependencies[I].Name = 'lib-a') and (Loaded.Dependencies[I].Version = '1.0.0') then
        Found := True;
    AssertTrue('the sibling is a package dependency', Found);
    AssertEquals('inherited author', 'Suite Author', Loaded.Author);
    AssertEquals('inherited license', 'Apache-2.0', Loaded.License);
  finally
    Loaded.Free();
  end;
end;

procedure TTestModuleSourcePackage.TestArchiveCarriesTheProjectLicenceAndNotice;
var
  Entries: TStringList;
begin
  Entries := ArchiveEntries(Package('lib-b'));
  try
    AssertTrue('the project''s LICENSE', Entries.IndexOf('lib-b-1.0.0/LICENSE') >= 0);
    AssertTrue('the project''s NOTICE', Entries.IndexOf('lib-b-1.0.0/NOTICE') >= 0);
  finally
    Entries.Free();
  end;
end;

procedure TTestModuleSourcePackage.TestModuleLicenceIsPreferred;
var
  Entries: TStringList;
begin
  Entries := ArchiveEntries(Package('lib-a'));
  try
    AssertTrue('the module''s own licence', Entries.IndexOf('lib-a-1.0.0/LICENSE.txt') >= 0);
    AssertTrue('not the project''s as well', Entries.IndexOf('lib-a-1.0.0/LICENSE') < 0);
    AssertTrue('the project''s NOTICE still', Entries.IndexOf('lib-a-1.0.0/NOTICE') >= 0);
  finally
    Entries.Free();
  end;
end;

procedure TTestModuleSourcePackage.TestUnknownModuleRaises;
var
  Registry: TModuleRegistry;
  Raised: Boolean;
begin
  Registry := TModuleDiscoverer.DiscoverModules(FTempRoot + DirectorySeparator + 'project.xml');
  Raised := False;
  try
    TSourcePackageCommand.CreateForModule(nil, Registry, 'no-such-module');
  except
    on E: Exception do
      Raised := Pos('no-such-module', E.Message) >= 0;
  end;
  AssertTrue('an unknown module is reported', Raised);
end;

initialization
  RegisterTest(TTestAggregatedSourcePackage);
  RegisterTest(TTestModuleSourcePackage);

end.
