{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

// Parallel reactor builds: the -T / <threads> value (N or xC, as Maven's
// -T), the scheduler that starts a module once every module it depends on
// has been built, and where the thread count comes from.

unit PasBuild.Test.Reactor.Parallel;

interface

uses
  Classes, SysUtils, StrUtils, blaise.testing,
  PasBuild.Types, PasBuild.Config, PasBuild.CLI,
  PasBuild.Reactor.Parallel;

type
  TTestThreadSpec = class(TTestCase)
  private
    procedure AssertSpec(const ASpec: string; ACpus, AExpected: Int);
    procedure AssertInvalid(const ASpec: string);
  published
    procedure TestWholeNumber;
    procedure TestOneIsSerial;
    procedure TestCoreMultiple;
    procedure TestFractionOfCores;
    procedure TestFractionRoundsDown;
    procedure TestTinyFractionIsAtLeastOne;
    procedure TestLowerCaseC;
    procedure TestInvalidSpecs;
  end;

  TTestReactorScheduler = class(TTestCase)
  private
    FScheduler: TReactorScheduler;
    procedure Add(const AName, ADeps: string);
    function Take(): string;
  protected
    procedure SetUp; override;
  published
    procedure TestIndependentModulesAreReadyAtOnce;
    procedure TestTakesInBuildOrder;
    procedure TestDependentWaitsForItsDependency;
    procedure TestDiamondWaitsForBothSides;
    procedure TestUnknownDependencyIsIgnored;
    procedure TestFailureStopsNewModules;
    procedure TestFailureLetsRunningModulesFinish;
    procedure TestNotStartedAfterFailure;
    procedure TestDoneWhenAllSucceeded;
    procedure TestRunningCount;
  end;

  TTestThreadsConfig = class(TTestCase)
  published
    procedure TestAggregatorThreads;
    procedure TestThreadsDefaultEmpty;
    procedure TestInvalidThreadsIsAnError;
    procedure TestThreadsOnlyInAggregator;
  end;

  TTestThreadsOption = class(TTestCase)
  private
    function Parse(const AArgs: string): TCommandLineArgs;
  published
    procedure TestShortOption;
    procedure TestLongInlineOption;
    procedure TestDefaultEmpty;
    procedure TestInvalidValueIsAnError;
    procedure TestMissingValueIsAnError;
    procedure TestReactorChildFlag;
    procedure TestUpToDateFlags;
    procedure TestOptionWinsOverProject;
    procedure TestProjectUsedWithoutOption;
    procedure TestSerialWithNeither;
  end;

implementation

{ TTestThreadSpec }

procedure TTestThreadSpec.AssertSpec(const ASpec: string; ACpus, AExpected: Int);
var
  Threads: Int;
begin
  AssertTrue('"' + ASpec + '" should be valid', ParseThreadSpec(ASpec, ACpus, Threads));
  AssertEquals('"' + ASpec + '" with ' + IntToStr(ACpus) + ' CPUs', AExpected, Threads);
end;

procedure TTestThreadSpec.AssertInvalid(const ASpec: string);
var
  Threads: Int;
begin
  AssertFalse('"' + ASpec + '" should be invalid', ParseThreadSpec(ASpec, 8, Threads));
end;

procedure TTestThreadSpec.TestWholeNumber;
begin
  AssertSpec('4', 12, 4);
end;

procedure TTestThreadSpec.TestOneIsSerial;
begin
  AssertSpec('1', 12, 1);
end;

procedure TTestThreadSpec.TestCoreMultiple;
begin
  AssertSpec('1C', 12, 12);
  AssertSpec('2C', 4, 8);
end;

procedure TTestThreadSpec.TestFractionOfCores;
begin
  AssertSpec('0.5C', 12, 6);
  AssertSpec('1.5C', 4, 6);
end;

procedure TTestThreadSpec.TestFractionRoundsDown;
begin
  { 0.6 x 12 = 7.2 }
  AssertSpec('0.6C', 12, 7);
end;

procedure TTestThreadSpec.TestTinyFractionIsAtLeastOne;
begin
  AssertSpec('0.01C', 8, 1);
end;

procedure TTestThreadSpec.TestLowerCaseC;
begin
  AssertSpec('0.5c', 8, 4);
end;

procedure TTestThreadSpec.TestInvalidSpecs;
begin
  AssertInvalid('');
  AssertInvalid('0');
  AssertInvalid('-2');
  AssertInvalid('0C');
  AssertInvalid('C');
  AssertInvalid('1.5');
  AssertInvalid('abc');
  AssertInvalid('2CC');
  AssertInvalid('.5C');
  AssertInvalid('1.C');
end;

{ TTestReactorScheduler }

procedure TTestReactorScheduler.SetUp;
begin
  FScheduler := TReactorScheduler.Create();
end;

procedure TTestReactorScheduler.Add(const AName, ADeps: string);
var
  Deps: TStringList;
begin
  Deps := TStringList.Create();
  if ADeps <> '' then
    Deps.CommaText := ADeps;
  FScheduler.AddModule(AName, Deps);
end;

{ The next module ready to start, or '' when none is. }
function TTestReactorScheduler.Take(): string;
begin
  if not FScheduler.TakeNext(Result) then
    Result := '';
end;

procedure TTestReactorScheduler.TestIndependentModulesAreReadyAtOnce;
begin
  Add('a', '');
  Add('b', '');
  Add('c', '');
  AssertEquals('a', Take());
  AssertEquals('b', Take());
  AssertEquals('c', Take());
  AssertEquals('', Take());
end;

procedure TTestReactorScheduler.TestTakesInBuildOrder;
begin
  Add('framework', '');
  Add('ide', 'framework');
  Add('svg2hvif', '');
  AssertEquals('framework', Take());
  AssertEquals('svg2hvif', Take());
  AssertEquals('', Take());
end;

procedure TTestReactorScheduler.TestDependentWaitsForItsDependency;
begin
  Add('framework', '');
  Add('ide', 'framework');
  Add('docview', 'framework');
  AssertEquals('framework', Take());
  AssertEquals('', Take());
  FScheduler.Finish('framework', True);
  AssertEquals('ide', Take());
  AssertEquals('docview', Take());
end;

procedure TTestReactorScheduler.TestDiamondWaitsForBothSides;
begin
  Add('core', '');
  Add('left', 'core');
  Add('right', 'core');
  Add('app', 'left,right');
  AssertEquals('core', Take());
  FScheduler.Finish('core', True);
  AssertEquals('left', Take());
  AssertEquals('right', Take());
  FScheduler.Finish('left', True);
  AssertEquals('', Take());
  FScheduler.Finish('right', True);
  AssertEquals('app', Take());
end;

procedure TTestReactorScheduler.TestUnknownDependencyIsIgnored;
begin
  { -m keeps only what the selected module needs; a dependency outside the
    build is not waited for }
  Add('ide', 'not-in-this-build');
  AssertEquals('ide', Take());
end;

procedure TTestReactorScheduler.TestFailureStopsNewModules;
begin
  Add('a', '');
  Add('b', '');
  Add('c', '');
  AssertEquals('a', Take());
  FScheduler.Finish('a', False);
  AssertEquals('', Take());
  AssertTrue(FScheduler.IsDone());
end;

procedure TTestReactorScheduler.TestFailureLetsRunningModulesFinish;
begin
  Add('a', '');
  Add('b', '');
  AssertEquals('a', Take());
  AssertEquals('b', Take());
  FScheduler.Finish('a', False);
  AssertFalse('b is still running', FScheduler.IsDone());
  FScheduler.Finish('b', True);
  AssertTrue(FScheduler.IsDone());
end;

procedure TTestReactorScheduler.TestNotStartedAfterFailure;
var
  NotStarted: TStringList;
begin
  Add('framework', '');
  Add('ide', 'framework');
  Add('docview', 'framework');
  AssertEquals('framework', Take());
  FScheduler.Finish('framework', False);
  NotStarted := FScheduler.NotStarted();
  AssertEquals(2, NotStarted.Count);
  AssertEquals('ide', NotStarted[0]);
  AssertEquals('docview', NotStarted[1]);
end;

procedure TTestReactorScheduler.TestDoneWhenAllSucceeded;
begin
  Add('a', '');
  Add('b', 'a');
  AssertFalse(FScheduler.IsDone());
  FScheduler.Finish(Take(), True);
  AssertFalse(FScheduler.IsDone());
  FScheduler.Finish(Take(), True);
  AssertTrue(FScheduler.IsDone());
  AssertEquals(0, FScheduler.NotStarted().Count);
end;

procedure TTestReactorScheduler.TestRunningCount;
begin
  Add('a', '');
  Add('b', '');
  AssertEquals(0, FScheduler.RunningCount());
  Take();
  Take();
  AssertEquals(2, FScheduler.RunningCount());
  FScheduler.Finish('a', True);
  AssertEquals(1, FScheduler.RunningCount());
end;

{ TTestThreadsConfig }

procedure TTestThreadsConfig.TestAggregatorThreads;
var
  Config: TProjectConfig;
begin
  Config := TConfigLoader.LoadProjectXML('fixtures/multi-module/threads-pom.xml');
  AssertEquals('0.5C', Config.BuildConfig.Threads);
end;

procedure TTestThreadsConfig.TestThreadsDefaultEmpty;
var
  Config: TProjectConfig;
begin
  Config := TConfigLoader.LoadProjectXML('fixtures/multi-module/packaging-pom.xml');
  AssertEquals('', Config.BuildConfig.Threads);
end;

procedure TTestThreadsConfig.TestInvalidThreadsIsAnError;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TConfigLoader.LoadProjectXML('fixtures/multi-module/threads-invalid.xml');
  except
    on E: EProjectConfigError do
    begin
      Raised := True;
      AssertTrue(E.Message, Pos('<threads>', E.Message) >= 0);
    end;
  end;
  AssertTrue('an invalid <threads> should be rejected', Raised);
end;

procedure TTestThreadsConfig.TestThreadsOnlyInAggregator;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TConfigLoader.LoadProjectXML('fixtures/multi-module/threads-application.xml');
  except
    on E: EProjectConfigError do
    begin
      Raised := True;
      AssertTrue(E.Message, Pos('aggregator', E.Message) >= 0);
    end;
  end;
  AssertTrue('<threads> outside an aggregator should be rejected', Raised);
end;

{ TTestThreadsOption }

function TTestThreadsOption.Parse(const AArgs: string): TCommandLineArgs;
var
  List: TStringList;
  Item: string;
begin
  List := TStringList.Create();
  for Item in SplitChar(AArgs, Ord(' ')) do
    List.Add(Item);
  Result := TArgumentParser.ParseArgumentList(List);
end;

procedure TTestThreadsOption.TestUpToDateFlags;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile');
  AssertFalse('off by default', Args.VerifyUpToDate or Args.Force);
  Args := Parse('compile --force');
  AssertEquals('', Args.ErrorMessage);
  AssertTrue(Args.Force);
  AssertFalse(Args.VerifyUpToDate);
  AssertTrue('--no-incremental compiles everything', Parse('compile --no-incremental').Force);
  AssertTrue(Parse('compile --verify-up-to-date').VerifyUpToDate);
end;

procedure TTestThreadsOption.TestShortOption;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile -T 4');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals('4', Args.Threads);
end;

procedure TTestThreadsOption.TestLongInlineOption;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --threads=0.6C');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals('0.6C', Args.Threads);
end;

procedure TTestThreadsOption.TestDefaultEmpty;
begin
  AssertEquals('', Parse('compile').Threads);
end;

procedure TTestThreadsOption.TestInvalidValueIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile -T many');
  AssertTrue(Args.ErrorMessage, Pos('-T', Args.ErrorMessage) >= 0);
end;

procedure TTestThreadsOption.TestMissingValueIsAnError;
begin
  AssertTrue(Parse('compile -T').ErrorMessage <> '');
end;

procedure TTestThreadsOption.TestReactorChildFlag;
begin
  AssertFalse(Parse('compile').ReactorChild);
  AssertTrue(Parse('compile -m core --reactor-child').ReactorChild);
end;

procedure TTestThreadsOption.TestOptionWinsOverProject;
begin
  AssertEquals(2, ResolveThreadCount('2', '0.5C', 12));
end;

procedure TTestThreadsOption.TestProjectUsedWithoutOption;
begin
  AssertEquals(6, ResolveThreadCount('', '0.5C', 12));
end;

procedure TTestThreadsOption.TestSerialWithNeither;
begin
  AssertEquals(1, ResolveThreadCount('', '', 12));
end;

initialization
  RegisterTest(TTestThreadSpec);
  RegisterTest(TTestReactorScheduler);
  RegisterTest(TTestThreadsConfig);
  RegisterTest(TTestThreadsOption);
end.
