{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

// What pasbuild init writes for the compiler a project targets: the
// <compilers> declaration, and sources and a test runner that compiler
// accepts (FPC: the objfpc mode switch and FPCUnit; Blaise: no mode switch
// and blaise.testing).

unit PasBuild.Test.Init;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.Types, PasBuild.Config, PasBuild.Command.Init;

type
  TTestInitForCompiler = class(TTestCase)
  private
    function NewInit(const ACompiler, AMinimum: string): TInitCommand;
    function LoadXml(const AXml: string; AModule: Boolean = False): TProjectConfig;
  published
    procedure TestBlaiseProjectDeclaresBlaise;
    procedure TestFpcProjectDeclaresFpc;
    procedure TestNoMinimumVersion;
    procedure TestBlaiseSourcesHaveNoModeSwitch;
    procedure TestFpcSourcesUseObjfpcAndFpcUnit;
    procedure TestAggregatorDeclaresModulesInherit;
    procedure TestDefaultMinimumDropsPreRelease;
    { The compiler init offers: the one PASBUILD_COMPILER or --compiler
      names, else the start-up compiler when it is installed, else blaise }
    procedure TestChosenCompilerIsTheDefaultEvenWhenMissing;
    procedure TestInstalledCompilerIsTheDefault;
    procedure TestBlaiseWhenTheStartupCompilerIsMissing;
    procedure TestBlaiseProjectHasDebugAndReleaseProfiles;
    procedure TestBlaiseAggregatorHasProfilesModulesInherit;
    procedure TestFpcProjectHasNoProfiles;
  end;

implementation

function TTestInitForCompiler.NewInit(const ACompiler, AMinimum: string): TInitCommand;
begin
  Result := TInitCommand.Create(TProjectConfig.Create(), TStringList.Create());
  Result.Compiler := ACompiler;
  Result.MinimumCompilerVersion := AMinimum;
end;

function TTestInitForCompiler.LoadXml(const AXml: string; AModule: Boolean): TProjectConfig;
var
  Path: string;
begin
  Path := IncludeTrailingPathDelimiter(GetTempDir()) +
    'pasbuild-init-' + IntToStr(GetProcessID()) + '.xml';
  WriteFile(Path, AXml);
  try
    Result := TConfigLoader.LoadProjectXML(Path, AModule);
  finally
    DeleteFile(Path);
  end;
end;

procedure TTestInitForCompiler.TestBlaiseProjectDeclaresBlaise;
var
  Config: TProjectConfig;
  Xml: string;
begin
  Xml := NewInit('blaise', '0.16.0').GenerateProjectXML(
    'demo', '1.0.0', 'Me', 'MIT', 'application');
  AssertEquals('no <framework>: PasBuild has not read it since a0985f7', -1,
    Pos('<framework>', Xml));
  Config := LoadXml(Xml);
  AssertEquals(1, Length(Config.Compilers));
  AssertEquals('blaise', Config.Compilers[0].Name);
  AssertEquals('0.16.0', Config.Compilers[0].MinimumVersion);
  AssertEquals('no FPCUnit options for the blaise.testing runner', 0,
    Config.TestConfig.FrameworkOptions.Count);
end;

procedure TTestInitForCompiler.TestFpcProjectDeclaresFpc;
var
  Config: TProjectConfig;
begin
  Config := LoadXml(NewInit('fpc', '3.2.2').GenerateProjectXML(
    'demo', '1.0.0', 'Me', 'MIT', 'library'));
  AssertEquals(1, Length(Config.Compilers));
  AssertEquals('fpc', Config.Compilers[0].Name);
  AssertEquals('3.2.2', Config.Compilers[0].MinimumVersion);
end;

procedure TTestInitForCompiler.TestNoMinimumVersion;
var
  Config: TProjectConfig;
begin
  Config := LoadXml(NewInit('blaise', '').GenerateProjectXML(
    'demo', '1.0.0', 'Me', 'MIT', 'application'));
  AssertEquals(1, Length(Config.Compilers));
  AssertEquals('', Config.Compilers[0].MinimumVersion);
end;

procedure TTestInitForCompiler.TestBlaiseSourcesHaveNoModeSwitch;
var
  Init: TInitCommand;
begin
  Init := NewInit('blaise', '0.16.0');
  AssertEquals('Main', -1, Pos('{$mode', Init.GenerateMainPas('demo')));
  AssertEquals('TestRunner', -1, Pos('{$mode', Init.GenerateTestRunnerPas('demo')));
  AssertEquals('library unit', -1, Pos('{$mode', Init.GenerateSampleLibraryUnit('demo-core')));
  AssertTrue('blaise.testing', Pos('blaise.testing', Init.GenerateTestRunnerPas('demo')) >= 0);
  AssertEquals('no FPCUnit', -1, Pos('fpcunit', Init.GenerateTestRunnerPas('demo')));
end;

procedure TTestInitForCompiler.TestFpcSourcesUseObjfpcAndFpcUnit;
var
  Init: TInitCommand;
begin
  Init := NewInit('fpc', '3.2.2');
  AssertTrue('Main', Pos('{$mode objfpc}{$H+}', Init.GenerateMainPas('demo')) >= 0);
  AssertTrue('TestRunner mode', Pos('{$mode objfpc}{$H+}', Init.GenerateTestRunnerPas('demo')) >= 0);
  AssertTrue('FPCUnit', Pos('fpcunit, testregistry, consoletestrunner',
    Init.GenerateTestRunnerPas('demo')) >= 0);
  AssertEquals('no blaise.testing', -1, Pos('blaise.testing', Init.GenerateTestRunnerPas('demo')));
end;

procedure TTestInitForCompiler.TestAggregatorDeclaresModulesInherit;
var
  Init: TInitCommand;
  Modules: TStringList;
  Aggregator, Module: TProjectConfig;
begin
  Init := NewInit('blaise', '0.16.0');
  Modules := TStringList.Create();
  Modules.Add('core');
  Aggregator := LoadXml(Init.GeneratePomProjectXML('demo', '1.0.0', 'Me', 'MIT', Modules));
  AssertEquals('aggregator declares', 1, Length(Aggregator.Compilers));
  AssertEquals('blaise', Aggregator.Compilers[0].Name);
  Module := LoadXml(Init.GenerateModuleProjectXML('core', '1.0.0', 'Me', 'MIT', 'application'), True);
  AssertEquals('module inherits rather than repeating', 0, Length(Module.Compilers));
  AssertEquals('no FPCUnit options in the module', 0, Module.TestConfig.FrameworkOptions.Count);
end;

procedure TTestInitForCompiler.TestDefaultMinimumDropsPreRelease;
begin
  AssertEquals('0.16.0', TInitCommand.DefaultMinimumVersion('0.16.0-SNAPSHOT'));
  AssertEquals('3.2.2', TInitCommand.DefaultMinimumVersion('3.2.2'));
  AssertEquals('', TInitCommand.DefaultMinimumVersion(''));
end;

procedure TTestInitForCompiler.TestChosenCompilerIsTheDefaultEvenWhenMissing;
begin
  AssertEquals('blaise', TInitCommand.DefaultCompiler(True, 'Blaise', False));
  AssertEquals('fpc', TInitCommand.DefaultCompiler(True, 'FPC', False));
  AssertEquals('fpc', TInitCommand.DefaultCompiler(True, 'FPC', True));
end;

procedure TTestInitForCompiler.TestInstalledCompilerIsTheDefault;
begin
  AssertEquals('fpc', TInitCommand.DefaultCompiler(False, 'FPC', True));
  AssertEquals('blaise', TInitCommand.DefaultCompiler(False, 'Blaise', True));
end;

procedure TTestInitForCompiler.TestBlaiseWhenTheStartupCompilerIsMissing;
begin
  AssertEquals('blaise', TInitCommand.DefaultCompiler(False, 'FPC', False));
end;

procedure TTestInitForCompiler.TestBlaiseProjectHasDebugAndReleaseProfiles;
var
  Config: TProjectConfig;
  Debug, Release: TProfile;
begin
  Config := LoadXml(NewInit('blaise', '0.16.0').GenerateProjectXML(
    'demo', '1.0.0', 'Me', 'MIT', 'application'));
  Debug := Config.Profiles.FindById('debug');
  AssertNotNull('debug profile', Debug);
  AssertTrue('OPDF debug information, so a debugger has something to read',
    Debug.CompilerOptions.IndexOf('--debug-opdf') >= 0);
  AssertTrue('DEBUG define', Debug.Defines.IndexOf('DEBUG') >= 0);
  Release := Config.Profiles.FindById('release');
  AssertNotNull('release profile', Release);
  AssertTrue('RELEASE define', Release.Defines.IndexOf('RELEASE') >= 0);
end;

procedure TTestInitForCompiler.TestBlaiseAggregatorHasProfilesModulesInherit;
var
  Init: TInitCommand;
  Modules: TStringList;
  Aggregator, Module: TProjectConfig;
begin
  Init := NewInit('blaise', '0.16.0');
  Modules := TStringList.Create();
  Modules.Add('core');
  Aggregator := LoadXml(Init.GeneratePomProjectXML('demo', '1.0.0', 'Me', 'MIT', Modules));
  AssertNotNull('aggregator debug profile', Aggregator.Profiles.FindById('debug'));
  AssertNotNull('aggregator release profile', Aggregator.Profiles.FindById('release'));
  Module := LoadXml(Init.GenerateModuleProjectXML('core', '1.0.0', 'Me', 'MIT', 'library'), True);
  AssertEquals('modules inherit the aggregator''s profiles', 0, Module.Profiles.Count);
end;

procedure TTestInitForCompiler.TestFpcProjectHasNoProfiles;
var
  Config: TProjectConfig;
begin
  Config := LoadXml(NewInit('fpc', '3.2.2').GenerateProjectXML(
    'demo', '1.0.0', 'Me', 'MIT', 'application'));
  AssertEquals(0, Config.Profiles.Count);
end;

initialization
  RegisterTest(TTestInitForCompiler);

end.
