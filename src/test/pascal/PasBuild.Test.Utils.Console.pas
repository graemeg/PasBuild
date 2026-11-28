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

initialization
  RegisterTest(TTestUtilsConsoleWriteColor);

end.
