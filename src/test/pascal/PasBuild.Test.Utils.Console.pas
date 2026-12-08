{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Utils.Console;

interface

uses
  SysUtils, blaise.testing,
  PasBuild.Utils.Console;

type
  TTestUtilsConsoleWriteColor = class(TTestCase)
  published
    procedure TestStdOutIsConsole;
    procedure TestWriteColorRedirected;
    procedure TestColorTextOnATerminal;
  end;

  { --color=auto|always|never and NO_COLOR (https://no-color.org). }
  TTestUtilsConsoleColorMode = class(TTestCase)
  published
    procedure TestColorModeFromString;
    procedure TestColorModeFromStringIgnoresCase;
    procedure TestUnknownColorModeIsRejected;
    procedure TestAutoFollowsTheTerminal;
    procedure TestAutoHonoursNoColor;
    procedure TestEmptyNoColorIsIgnored;
    procedure TestNeverOnATerminal;
    procedure TestAlwaysWithoutATerminal;
    procedure TestAlwaysOverridesNoColor;
  end;

implementation

procedure TTestUtilsConsoleWriteColor.TestWriteColorRedirected;
begin
  AssertEquals('Writing to stdout without tty should have no control codes',
    'NoControlCodes', ColorText(scRed, 'NoControlCodes', StdOutIsConsole()));
end;

procedure TTestUtilsConsoleWriteColor.TestStdOutIsConsole;
begin
  AssertFalse('Stdout run from test process should not be a console/tty',
    StdOutIsConsole());
end;

procedure TTestUtilsConsoleWriteColor.TestColorTextOnATerminal;
begin
  AssertEquals(#27'[31mred'#27'[0m', ColorText(scRed, 'red', True));
  AssertEquals(#27'[92mok'#27'[0m', ColorText(scBrightGreen, 'ok', True));
end;

{ TTestUtilsConsoleColorMode }

procedure TTestUtilsConsoleColorMode.TestColorModeFromString;
var
  Mode: TColorMode;
begin
  AssertTrue(ColorModeFromString('auto', Mode));
  AssertTrue(Mode = cmAuto);
  AssertTrue(ColorModeFromString('always', Mode));
  AssertTrue(Mode = cmAlways);
  AssertTrue(ColorModeFromString('never', Mode));
  AssertTrue(Mode = cmNever);
end;

procedure TTestUtilsConsoleColorMode.TestColorModeFromStringIgnoresCase;
var
  Mode: TColorMode;
begin
  AssertTrue(ColorModeFromString('Never', Mode));
  AssertTrue(Mode = cmNever);
end;

procedure TTestUtilsConsoleColorMode.TestUnknownColorModeIsRejected;
var
  Mode: TColorMode;
begin
  AssertFalse(ColorModeFromString('sometimes', Mode));
  AssertFalse(ColorModeFromString('', Mode));
end;

procedure TTestUtilsConsoleColorMode.TestAutoFollowsTheTerminal;
begin
  AssertTrue(ShouldColor(cmAuto, True, ''));
  AssertFalse(ShouldColor(cmAuto, False, ''));
end;

procedure TTestUtilsConsoleColorMode.TestAutoHonoursNoColor;
begin
  AssertFalse(ShouldColor(cmAuto, True, '1'));
end;

procedure TTestUtilsConsoleColorMode.TestEmptyNoColorIsIgnored;
begin
  // no-color.org: only a NO_COLOR that is present and not empty counts
  AssertTrue(ShouldColor(cmAuto, True, ''));
end;

procedure TTestUtilsConsoleColorMode.TestNeverOnATerminal;
begin
  AssertFalse(ShouldColor(cmNever, True, ''));
end;

procedure TTestUtilsConsoleColorMode.TestAlwaysWithoutATerminal;
begin
  AssertTrue(ShouldColor(cmAlways, False, ''));
end;

procedure TTestUtilsConsoleColorMode.TestAlwaysOverridesNoColor;
begin
  AssertTrue(ShouldColor(cmAlways, False, '1'));
end;

initialization
  RegisterTest(TTestUtilsConsoleWriteColor);
  RegisterTest(TTestUtilsConsoleColorMode);

end.
