{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

{ The compilers a project declares in project.xml (<compilers>): parsed,
  inherited by modules from their aggregator, checked before a build, and
  written into the registry manifest that publish generates. }

unit PasBuild.Test.Compilers;

interface

uses
  Classes, SysUtils, Generics.Collections, blaise.testing,
  PasBuild.Types, PasBuild.Config, PasBuild.ModuleDiscovery, PasBuild.Utils,
  PasBuild.Compiler.Blaise, PasBuild.Compiler.Factory, PasBuild.Settings,
  PasBuild.Command.Publish;

type
  TTestCompilersDeclaration = class(TTestCase)
  published
    procedure TestParsesEachCompilerLowerCased;
    procedure TestMinimumVersionIsOptional;
    procedure TestNoDeclarationMeansAnyCompiler;
    procedure TestCompilerWithoutNameIsAnError;
    procedure TestModuleInheritsAggregatorCompilers;
    procedure TestModuleKeepsItsOwnCompilers;
  end;

  TTestCompilerSupportCheck = class(TTestCase)
  published
    procedure TestNothingDeclaredSupportsAll;
    procedure TestListedCompilerIsSupported;
    procedure TestUnlistedCompilerIsRefused;
    procedure TestOlderCompilerIsRefused;
    procedure TestPreReleaseOfTheMinimumIsAccepted;
    procedure TestUnknownCompilerVersionIsNotRefused;
    { A registry package's minimum compiler version: the message a
      consumer sees }
    procedure TestPackageMinimumMet;
    procedure TestPackageCompilerTooOld;
    procedure TestPackageCompilerVersionUnknown;
  end;

  { Which compiler executable a run uses: --compiler, else the project's
    declared compilers (PASBUILD_COMPILER when it is one of them, else the
    path settings.xml gives, else the name on the PATH), else
    PASBUILD_COMPILER, else fpc. }
  TTestCompilerChoice = class(TTestCase)
  published
    procedure TestExplicitCompilerWins;
    procedure TestNoDeclarationUsesTheEnvironment;
    procedure TestNoDeclarationNoEnvironmentIsFpc;
    procedure TestDeclarationBeatsAnotherKindInTheEnvironment;
    procedure TestEnvironmentUsedWhenItIsTheDeclaredKind;
    procedure TestEnvironmentUsedWhenItIsAnyDeclaredKind;
    procedure TestSettingsGiveTheDeclaredCompilersPath;
    procedure TestSettingsParseCompilerPaths;
    procedure TestSettingsPathMayStartAtHome;
  end;

  { A compiler that cannot be started (not installed, not on the PATH):
    probing it is quiet, its backend says it was not found and keeps the
    kind the project declares or its name suggests, and a build names the
    missing compiler. }
  TTestMissingCompiler = class(TTestCase)
  published
    procedure TestProbeReportsNotStarted;
    procedure TestMissingCompilerIsNotFound;
    procedure TestMissingCompilerTakesTheDeclaredKind;
    procedure TestMissingCompilerNamedBlaiseIsBlaise;
    procedure TestMissingCompilerOtherwiseIsFpc;
    procedure TestNotFoundMessageNamesTheCompilerAndTheRemedies;
  end;

  TTestPublishedCompilers = class(TTestCase)
  protected
    procedure SetUp; override;
  published
    procedure TestDeclaredCompilersArePublished;
    procedure TestUndeclaredPublishesTheActiveCompiler;
  end;

implementation

const
  Fixtures = 'fixtures/';

type
  { A Blaise backend whose version does not depend on a Blaise binary. }
  TFixedBlaiseBackend = class(TBlaiseBackend)
  public
    function GetVersion: string; override;
  end;

function TFixedBlaiseBackend.GetVersion: string;
begin
  Result := '0.16.0';
end;

function Requirement(const AName, AMinimum: string): TCompilerRequirement;
begin
  Result.Name := AName;
  Result.MinimumVersion := AMinimum;
end;

{ TTestCompilersDeclaration }

procedure TTestCompilersDeclaration.TestParsesEachCompilerLowerCased;
var
  Config: TProjectConfig;
begin
  Config := TConfigLoader.LoadProjectXML(Fixtures + 'compilers/two-compilers.xml');
  AssertEquals('count', 2, Length(Config.Compilers));
  AssertEquals('fpc', Config.Compilers[0].Name);
  AssertEquals('3.2.2', Config.Compilers[0].MinimumVersion);
  AssertEquals('names are lower-cased', 'blaise', Config.Compilers[1].Name);
  AssertEquals('0.16.0', Config.Compilers[1].MinimumVersion);
end;

procedure TTestCompilersDeclaration.TestMinimumVersionIsOptional;
var
  Config: TProjectConfig;
begin
  Config := TConfigLoader.LoadProjectXML(Fixtures + 'compilers/no-minimum.xml');
  AssertEquals(1, Length(Config.Compilers));
  AssertEquals('blaise', Config.Compilers[0].Name);
  AssertEquals('', Config.Compilers[0].MinimumVersion);
end;

procedure TTestCompilersDeclaration.TestNoDeclarationMeansAnyCompiler;
var
  Config: TProjectConfig;
begin
  Config := TConfigLoader.LoadProjectXML(Fixtures + 'project-metadata/description-only.xml');
  AssertEquals(0, Length(Config.Compilers));
end;

procedure TTestCompilersDeclaration.TestCompilerWithoutNameIsAnError;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TConfigLoader.LoadProjectXML(Fixtures + 'compilers/missing-name.xml');
  except
    on E: EProjectConfigError do
      Raised := Pos('<compiler>', E.Message) >= 0;
  end;
  AssertTrue('EProjectConfigError naming <compiler>', Raised);
end;

procedure TTestCompilersDeclaration.TestModuleInheritsAggregatorCompilers;
var
  Registry: TModuleRegistry;
  Module: TModuleInfo;
begin
  Registry := TModuleDiscoverer.DiscoverModules(
    Fixtures + 'multi-module/compilers-inherit/project.xml');
  try
    Module := Registry.FindModuleByName('child-lib');
    AssertNotNull('child-lib found', Module);
    AssertEquals('inherited', 1, Length(Module.Config.Compilers));
    AssertEquals('blaise', Module.Config.Compilers[0].Name);
    AssertEquals('0.16.0', Module.Config.Compilers[0].MinimumVersion);
  finally
    Registry.Free();
  end;
end;

procedure TTestCompilersDeclaration.TestModuleKeepsItsOwnCompilers;
var
  Registry: TModuleRegistry;
  Module: TModuleInfo;
begin
  Registry := TModuleDiscoverer.DiscoverModules(
    Fixtures + 'multi-module/compilers-inherit/project.xml');
  try
    Module := Registry.FindModuleByName('child-own');
    AssertNotNull('child-own found', Module);
    AssertEquals('its own list, not merged', 1, Length(Module.Config.Compilers));
    AssertEquals('fpc', Module.Config.Compilers[0].Name);
  finally
    Registry.Free();
  end;
end;

{ TTestCompilerSupportCheck }

procedure TTestCompilerSupportCheck.TestNothingDeclaredSupportsAll;
var
  None: TCompilerRequirementArray;
begin
  None := nil;
  AssertEquals('', TUtils.CompilerSupportError(None, 'fpc', '3.2.2', 'p'));
end;

procedure TTestCompilerSupportCheck.TestListedCompilerIsSupported;
var
  Reqs: TCompilerRequirementArray;
begin
  SetLength(Reqs, 2);
  Reqs[0] := Requirement('fpc', '3.2.2');
  Reqs[1] := Requirement('blaise', '0.16.0');
  AssertEquals('', TUtils.CompilerSupportError(Reqs, 'blaise', '0.16.1', 'p'));
  AssertEquals('case does not matter', '',
    TUtils.CompilerSupportError(Reqs, 'FPC', '3.2.2', 'p'));
end;

procedure TTestCompilerSupportCheck.TestUnlistedCompilerIsRefused;
var
  Reqs: TCompilerRequirementArray;
  Msg: string;
begin
  SetLength(Reqs, 1);
  Reqs[0] := Requirement('blaise', '0.16.0');
  Msg := TUtils.CompilerSupportError(Reqs, 'fpc', '3.2.2', 'blaiseui');
  AssertTrue('refused: ' + Msg, Msg <> '');
  AssertTrue('names the project: ' + Msg, Pos('blaiseui', Msg) >= 0);
  AssertTrue('names the active compiler: ' + Msg, Pos('fpc', Msg) >= 0);
  AssertTrue('lists what is supported: ' + Msg, Pos('blaise 0.16.0', Msg) >= 0);
end;

procedure TTestCompilerSupportCheck.TestOlderCompilerIsRefused;
var
  Reqs: TCompilerRequirementArray;
  Msg: string;
begin
  SetLength(Reqs, 1);
  Reqs[0] := Requirement('blaise', '0.16.0');
  Msg := TUtils.CompilerSupportError(Reqs, 'blaise', '0.15.0', 'blaiseui');
  AssertTrue('refused: ' + Msg, Msg <> '');
  AssertTrue('gives both versions: ' + Msg,
    (Pos('0.16.0', Msg) >= 0) and (Pos('0.15.0', Msg) >= 0));
end;

procedure TTestCompilerSupportCheck.TestPreReleaseOfTheMinimumIsAccepted;
var
  Reqs: TCompilerRequirementArray;
begin
  SetLength(Reqs, 1);
  Reqs[0] := Requirement('blaise', '0.16.0');
  AssertEquals('a 0.16.0-SNAPSHOT build is a 0.16.0', '',
    TUtils.CompilerSupportError(Reqs, 'blaise', '0.16.0-SNAPSHOT', 'p'));
end;

procedure TTestCompilerSupportCheck.TestUnknownCompilerVersionIsNotRefused;
var
  Reqs: TCompilerRequirementArray;
begin
  SetLength(Reqs, 1);
  Reqs[0] := Requirement('blaise', '0.16.0');
  AssertEquals('a version that cannot be read is not held against it', '',
    TUtils.CompilerSupportError(Reqs, 'blaise', '', 'p'));
end;

procedure TTestCompilerSupportCheck.TestPackageMinimumMet;
begin
  AssertEquals('', TUtils.PackageCompilerVersionError('fpgui-framework:2.1.1', 'fpc', '3.2.2', '3.2.2'));
  AssertEquals('no minimum', '', TUtils.PackageCompilerVersionError('p:1.0.0', 'fpc', '', ''));
end;

procedure TTestCompilerSupportCheck.TestPackageCompilerTooOld;
var
  Msg: string;
begin
  Msg := TUtils.PackageCompilerVersionError('fpgui-framework:2.1.1', 'fpc', '3.2.2', '3.0.4');
  AssertTrue('names the package: ' + Msg, Pos('fpgui-framework:2.1.1', Msg) >= 0);
  AssertTrue('the minimum: ' + Msg, Pos('fpc 3.2.2 or later', Msg) >= 0);
  AssertTrue('what was found: ' + Msg, Pos('fpc 3.0.4', Msg) >= 0);
end;

{ No version at all means the compiler could not be run (not installed, not
  on the PATH): saying "but found" with nothing after it told the user
  nothing. }
procedure TTestCompilerSupportCheck.TestPackageCompilerVersionUnknown;
var
  Msg: string;
begin
  Msg := TUtils.PackageCompilerVersionError('fpgui-framework:2.1.1', 'fpc', '3.2.2', '');
  AssertTrue('refused: ' + Msg, Msg <> '');
  AssertTrue('says the compiler could not be run: ' + Msg,
    Pos('could not be run', Msg) >= 0);
  AssertTrue('says how to point PasBuild at it: ' + Msg,
    (Pos('settings.xml', Msg) >= 0) and (Pos('--compiler', Msg) >= 0));
  AssertEquals('no dangling "found"', -1, Pos('found', Msg));
end;

{ TTestCompilerChoice }

{ What kind of compiler an executable is, without running it: a path whose
  name contains 'blaise' is Blaise, anything else FPC. }
function FakeKindOf(const AExecutable: string): string;
begin
  if Pos('blaise', LowerCase(AExecutable)) >= 0 then
    Result := 'blaise'
  else
    Result := 'fpc';
end;

function Declared(const ANames: array of string): TCompilerRequirementArray;
var
  I: Int;
begin
  SetLength(Result, Length(ANames));
  for I := 0 to High(ANames) do
    Result[I] := Requirement(ANames[I], '');
end;

function NoPaths(): TDictionary<string, string>;
begin
  Result := TDictionary<string, string>.Create();
end;

procedure TTestCompilerChoice.TestExplicitCompilerWins;
begin
  AssertEquals('/opt/fpc/bin/fpc', TCompilerBackendFactory.ChooseExecutable(
    '/opt/fpc/bin/fpc', '/home/me/blaise', Declared(['blaise']), NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestNoDeclarationUsesTheEnvironment;
begin
  AssertEquals('/home/me/blaise', TCompilerBackendFactory.ChooseExecutable(
    '', '/home/me/blaise', nil, NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestNoDeclarationNoEnvironmentIsFpc;
begin
  AssertEquals('fpc', TCompilerBackendFactory.ChooseExecutable(
    '', '', nil, NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestDeclarationBeatsAnotherKindInTheEnvironment;
begin
  AssertEquals('fpGUI declares fpc; a Blaise in the environment is passed over',
    'fpc', TCompilerBackendFactory.ChooseExecutable(
      '', '/home/me/blaise', Declared(['fpc']), NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestEnvironmentUsedWhenItIsTheDeclaredKind;
begin
  AssertEquals('BlaiseUI declares blaise; the environment says where',
    '/home/me/blaise', TCompilerBackendFactory.ChooseExecutable(
      '', '/home/me/blaise', Declared(['blaise']), NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestEnvironmentUsedWhenItIsAnyDeclaredKind;
begin
  AssertEquals('not only the first declared compiler',
    '/home/me/blaise', TCompilerBackendFactory.ChooseExecutable(
      '', '/home/me/blaise', Declared(['fpc', 'blaise']), NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestSettingsGiveTheDeclaredCompilersPath;
var
  Paths: TDictionary<string, string>;
begin
  Paths := TDictionary<string, string>.Create();
  Paths['blaise'] := '/opt/blaise/bin/blaise';
  AssertEquals('/opt/blaise/bin/blaise', TCompilerBackendFactory.ChooseExecutable(
    '', '/usr/bin/fpc', Declared(['blaise']), Paths, @FakeKindOf));
  AssertEquals('no path for it: the name, found on the PATH', 'blaise',
    TCompilerBackendFactory.ChooseExecutable(
      '', '', Declared(['blaise']), NoPaths(), @FakeKindOf));
end;

procedure TTestCompilerChoice.TestSettingsParseCompilerPaths;
var
  Path: string;
  Settings: TSettings;
begin
  Path := IncludeTrailingPathDelimiter(GetTempDir()) +
    'pasbuild-settings-compilers-' + IntToStr(GetProcessID()) + '.xml';
  WriteFile(Path,
    '<?xml version="1.0" encoding="UTF-8"?>' + LineEnding +
    '<settings>' + LineEnding +
    '  <compilers>' + LineEnding +
    '    <compiler>' + LineEnding +
    '      <name>Blaise</name>' + LineEnding +
    '      <path>/opt/blaise/bin/blaise</path>' + LineEnding +
    '    </compiler>' + LineEnding +
    '  </compilers>' + LineEnding +
    '</settings>');
  Settings := TSettingsLoader.LoadSettings(Path);
  try
    AssertEquals('/opt/blaise/bin/blaise', Settings.CompilerPaths['blaise']);
  finally
    Settings.Free();
    DeleteFile(Path);
  end;
end;

{ A path written from the home directory, as a shell would take it
  (~/devel/blaise/compiler/target/blaise). }
procedure TTestCompilerChoice.TestSettingsPathMayStartAtHome;
var
  Path: string;
  Settings: TSettings;
begin
  Path := IncludeTrailingPathDelimiter(GetTempDir()) +
    'pasbuild-settings-home-' + IntToStr(GetProcessID()) + '.xml';
  WriteFile(Path,
    '<settings><compilers><compiler><name>blaise</name>' +
    '<path>~/devel/blaise/bin/blaise</path>' +
    '</compiler></compilers></settings>');
  Settings := TSettingsLoader.LoadSettings(Path);
  try
    AssertEquals(GetUserDir() + 'devel/blaise/bin/blaise', Settings.CompilerPaths['blaise']);
  finally
    Settings.Free();
    DeleteFile(Path);
  end;
end;

{ TTestPublishedCompilers }

procedure TTestPublishedCompilers.SetUp;
begin
  TUtils.SetCompilerBackend(TFixedBlaiseBackend.Create('blaise'));
end;

procedure TTestPublishedCompilers.TestDeclaredCompilersArePublished;
var
  Config: TProjectConfig;
  Manifest: string;
begin
  Config := TConfigLoader.LoadProjectXML(Fixtures + 'compilers/two-compilers.xml');
  Manifest := TPublishCommand.GenerateVersionManifest(Config,
    'https://example.org/dual-lib-1.0.0-src.zip', 'abc', 10);
  AssertTrue('fpc listed', Pos('<name>fpc</name>', Manifest) >= 0);
  AssertTrue('its declared minimum', Pos('<minimumVersion>3.2.2</minimumVersion>', Manifest) >= 0);
  AssertTrue('blaise listed', Pos('<name>blaise</name>', Manifest) >= 0);
  AssertTrue('its declared minimum', Pos('<minimumVersion>0.16.0</minimumVersion>', Manifest) >= 0);
end;

procedure TTestPublishedCompilers.TestUndeclaredPublishesTheActiveCompiler;
var
  Config: TProjectConfig;
  Manifest: string;
begin
  Config := TConfigLoader.LoadProjectXML(Fixtures + 'project-metadata/description-only.xml');
  Manifest := TPublishCommand.GenerateVersionManifest(Config,
    'https://example.org/test-app-1.0.0-src.zip', 'abc', 10);
  AssertTrue('the active compiler', Pos('<name>blaise</name>', Manifest) >= 0);
  AssertTrue('its version as the minimum',
    Pos('<minimumVersion>0.16.0</minimumVersion>', Manifest) >= 0);
  AssertEquals('only that one', -1, Pos('<name>fpc</name>', Manifest));
end;

{ TTestMissingCompiler }

const
  MissingCompiler = 'pasbuild-no-such-compiler';

procedure TTestMissingCompiler.TestProbeReportsNotStarted;
var
  Output: string;
  Started: Boolean;
begin
  Started := True;
  AssertTrue('a failure exit code',
    TUtils.ProbeProcess(MissingCompiler, ['--help'], Output, Started) <> 0);
  AssertFalse('not started', Started);
  AssertEquals('no output', '', Output);
end;

procedure TTestMissingCompiler.TestMissingCompilerIsNotFound;
begin
  AssertFalse(TCompilerBackendFactory.CreateFromExecutable(MissingCompiler).Found);
end;

procedure TTestMissingCompiler.TestMissingCompilerTakesTheDeclaredKind;
begin
  AssertEquals('Blaise',
    TCompilerBackendFactory.CreateFromExecutable(MissingCompiler, 'blaise').Name());
  AssertEquals('FPC',
    TCompilerBackendFactory.CreateFromExecutable(MissingCompiler, 'fpc').Name());
end;

procedure TTestMissingCompiler.TestMissingCompilerNamedBlaiseIsBlaise;
begin
  AssertEquals('bare name', 'Blaise',
    TCompilerBackendFactory.CreateFromExecutable('blaise').Name());
  AssertEquals('a path with .exe', 'Blaise',
    TCompilerBackendFactory.CreateFromExecutable('/no/such/dir/blaise.exe').Name());
end;

procedure TTestMissingCompiler.TestMissingCompilerOtherwiseIsFpc;
begin
  AssertEquals('FPC', TCompilerBackendFactory.CreateFromExecutable(MissingCompiler).Name());
end;

procedure TTestMissingCompiler.TestNotFoundMessageNamesTheCompilerAndTheRemedies;
var
  Msg: string;
begin
  Msg := TUtils.CompilerNotFoundError('blaise', 'btest');
  AssertTrue(Msg, Pos('btest needs blaise', Msg) >= 0);
  AssertTrue(Msg, Pos('could not be started', Msg) >= 0);
  AssertTrue(Msg, Pos('PATH', Msg) >= 0);
  AssertTrue(Msg, Pos('settings.xml', Msg) >= 0);
  AssertTrue(Msg, Pos('PASBUILD_COMPILER', Msg) >= 0);
  AssertTrue(Msg, Pos('--compiler', Msg) >= 0);
end;

initialization
  RegisterTest(TTestCompilersDeclaration);
  RegisterTest(TTestCompilerSupportCheck);
  RegisterTest(TTestCompilerChoice);
  RegisterTest(TTestMissingCompiler);
  RegisterTest(TTestPublishedCompilers);

end.
