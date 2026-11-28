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
  Classes, SysUtils, blaise.testing,
  PasBuild.Types, PasBuild.Config, PasBuild.ModuleDiscovery, PasBuild.Utils,
  PasBuild.Compiler.Blaise, PasBuild.Command.Publish;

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

initialization
  RegisterTest(TTestCompilersDeclaration);
  RegisterTest(TTestCompilerSupportCheck);
  RegisterTest(TTestPublishedCompilers);

end.
