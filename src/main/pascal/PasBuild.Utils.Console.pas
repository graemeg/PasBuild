{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Utils.Console;

{ Coloured console output.  Colours are ANSI escape sequences, written only
  when the stream is a terminal; on Windows, SysUtils.IsTerminal also turns
  on the console's escape processing (Windows 10 and later). }

interface

uses
  SysUtils;

type
  TSimpleColor = (
    scResetAll = 0,
    scBlack = 30,
    scRed = 31,
    scGreen = 32,
    scYellow = 33,
    scBlue = 34,
    scMagenta = 35,
    scCyan = 36,
    scWhite = 37,
    scBrightBlack = 90,
    scBrightRed = 91,
    scBrightGreen = 92,
    scBrightYellow = 93,
    scBrightBlue = 94,
    scBrightMagenta = 95,
    scBrightCyan = 96,
    scBrightWhite = 97
  );

{ AText in AColor's escape sequence when AColoured, else AText unchanged. }
function ColorText(AColor: TSimpleColor; const AText: string; AColoured: Boolean): string;

{ Write AText in AColor to standard output, or to standard error when
  AToStdErr; coloured only when that stream is a terminal. }
procedure WriteColor(AColor: TSimpleColor; const AText: string; AToStdErr: Boolean = False);

function StdOutIsConsole(): Boolean;
function StdErrIsConsole(): Boolean;

implementation

const
  ESC = #27;
  StdOutHandle = 1;

var
  { -1 until asked; then 0 or 1 }
  GStdOutIsConsole: Int = -1;
  GStdErrIsConsole: Int = -1;

function ColorText(AColor: TSimpleColor; const AText: string; AColoured: Boolean): string;
begin
  if AColoured then
    Result := ESC + '[' + IntToStr(Ord(AColor)) + 'm' + AText + ESC + '[0m'
  else
    Result := AText;
end;

procedure WriteColor(AColor: TSimpleColor; const AText: string; AToStdErr: Boolean = False);
begin
  if AToStdErr then
    Write(StdErr, ColorText(AColor, AText, StdErrIsConsole()))
  else
    Write(ColorText(AColor, AText, StdOutIsConsole()));
end;

function StdOutIsConsole(): Boolean;
begin
  if GStdOutIsConsole < 0 then
    if IsTerminal(StdOutHandle) then GStdOutIsConsole := 1 else GStdOutIsConsole := 0;
  Result := GStdOutIsConsole = 1;
end;

function StdErrIsConsole(): Boolean;
begin
  if GStdErrIsConsole < 0 then
    if IsTerminal(StdErr) then GStdErrIsConsole := 1 else GStdErrIsConsole := 0;
  Result := GStdErrIsConsole = 1;
end;

end.
