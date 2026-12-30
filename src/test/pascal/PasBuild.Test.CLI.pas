{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

// Command-line parsing: every option that takes a value accepts it as the
// next argument or after '=' (--profile release, --profile=release, GH #21),
// and an option PasBuild does not know is an error, not silently ignored.

unit PasBuild.Test.CLI;

interface

uses
  Classes, SysUtils, StrUtils, blaise.testing,
  PasBuild.CLI, PasBuild.Utils.Console;

type
  TTestArgumentParsing = class(TTestCase)
  private
    function Parse(const AArgs: string): TCommandLineArgs;
  published
    procedure TestCheckGoal;
    procedure TestSeparateValue;
    procedure TestInlineValue;
    procedure TestInlineValueForEveryValueOption;
    procedure TestInlineValueSplitsAtFirstEquals;
    procedure TestInlineProfileList;
    procedure TestEmptyInlineValueIsAnError;
    procedure TestFlagWithValueIsAnError;
    procedure TestUnknownOptionIsAnError;
    procedure TestUnknownInlineOptionIsAnError;
    procedure TestShortOptionHasNoInlineForm;
    procedure TestInlineCompilerFoundAnywhere;
    procedure TestColorDefaultsToAuto;
    procedure TestInlineColor;
    procedure TestSeparateColor;
    procedure TestUnknownColorIsAnError;
    procedure TestColorWithoutValueIsAnError;
    procedure TestColorFoundBeforeTheGoal;
  end;

implementation

{ AArgs is split on spaces; the first word is the goal. }
function TTestArgumentParsing.Parse(const AArgs: string): TCommandLineArgs;
var
  List: TStringList;
  Item: string;
begin
  List := TStringList.Create();
  for Item in SplitChar(AArgs, Ord(' ')) do
    List.Add(Item);
  Result := TArgumentParser.ParseArgumentList(List);
end;

procedure TTestArgumentParsing.TestCheckGoal;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('check -m core');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals(Ord(bgCheck), Ord(Args.Goal));
end;

procedure TTestArgumentParsing.TestSeparateValue;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --profile release -m core');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals(1, Args.ProfileIds.Count);
  AssertEquals('release', Args.ProfileIds[0]);
  AssertEquals('core', Args.SelectedModule);
end;

procedure TTestArgumentParsing.TestInlineValue;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --profile=release --module=core');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals(1, Args.ProfileIds.Count);
  AssertEquals('release', Args.ProfileIds[0]);
  AssertEquals('core', Args.SelectedModule);
end;

procedure TTestArgumentParsing.TestInlineValueForEveryValueOption;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('publish --file=other.xml --archive-url=https://example.org/a.zip ' +
    '--registry=mine --sha256=abc --compiler=/opt/blaise');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals('other.xml', Args.ProjectFile);
  AssertEquals('https://example.org/a.zip', Args.ArchiveUrl);
  AssertEquals('mine', Args.RegistryId);
  AssertEquals('abc', Args.Sha256Override);
  AssertEquals('/opt/blaise', Args.CompilerExecutable);
end;

procedure TTestArgumentParsing.TestInlineValueSplitsAtFirstEquals;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('publish --archive-url=https://example.org/get?file=a.zip');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals('https://example.org/get?file=a.zip', Args.ArchiveUrl);
end;

procedure TTestArgumentParsing.TestInlineProfileList;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --profile=base,debug');
  AssertEquals('', Args.ErrorMessage);
  AssertEquals(2, Args.ProfileIds.Count);
  AssertEquals('base', Args.ProfileIds[0]);
  AssertEquals('debug', Args.ProfileIds[1]);
end;

procedure TTestArgumentParsing.TestEmptyInlineValueIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --profile=');
  AssertEquals('Option --profile requires a profile ID', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestFlagWithValueIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --verbose=yes');
  AssertEquals('Option --verbose takes no value', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestUnknownOptionIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --bogus');
  AssertEquals('Unknown option: --bogus', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestUnknownInlineOptionIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --bogus=1');
  AssertEquals('Unknown option: --bogus', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestShortOptionHasNoInlineForm;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile -p=release');
  AssertEquals('Unknown option: -p=release', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestInlineCompilerFoundAnywhere;
var
  Args: TCommandLineArgs;
begin
  { The compiler is chosen before help is shown, so the pre-pass must see
    --compiler=PATH even when it follows --help. }
  Args := Parse('--help --compiler=/opt/blaise');
  AssertTrue(Args.ShowHelp);
  AssertEquals('/opt/blaise', Args.CompilerExecutable);
end;

procedure TTestArgumentParsing.TestColorDefaultsToAuto;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile');
  AssertTrue(Args.ColorMode = cmAuto);
end;

procedure TTestArgumentParsing.TestInlineColor;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --color=never');
  AssertEquals('', Args.ErrorMessage);
  AssertTrue(Args.ColorMode = cmNever);
end;

procedure TTestArgumentParsing.TestSeparateColor;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --color always');
  AssertEquals('', Args.ErrorMessage);
  AssertTrue(Args.ColorMode = cmAlways);
end;

procedure TTestArgumentParsing.TestUnknownColorIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --color=sometimes');
  AssertEquals('Option --color requires auto, always or never', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestColorWithoutValueIsAnError;
var
  Args: TCommandLineArgs;
begin
  Args := Parse('compile --color');
  AssertEquals('Option --color requires auto, always or never', Args.ErrorMessage);
end;

procedure TTestArgumentParsing.TestColorFoundBeforeTheGoal;
var
  Args: TCommandLineArgs;
begin
  { Help and parse errors are printed too, so the pre-pass must see --color
    even when parsing never reaches it. }
  Args := Parse('--help --color=never');
  AssertTrue(Args.ShowHelp);
  AssertTrue(Args.ColorMode = cmNever);
  Args := Parse('compile --bogus --color=never');
  AssertEquals('Unknown option: --bogus', Args.ErrorMessage);
  AssertTrue(Args.ColorMode = cmNever);
end;

initialization
  RegisterTest(TTestArgumentParsing);

end.
