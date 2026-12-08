{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Utils.Console;

{ Coloured console output.  Colours are ANSI escape sequences.  The colour
  mode (--color) decides when they are written: by default (auto) only when
  the stream is a terminal and NO_COLOR is not set (https://no-color.org).
  On Windows, SysUtils.IsTerminal also turns on the console's escape
  processing (Windows 10 and later). }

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

  { When output is coloured: auto (a terminal, without NO_COLOR), always or
    never. }
  TColorMode = (cmAuto, cmAlways, cmNever);

{ AText in AColor's escape sequence when AColoured, else AText unchanged. }
function ColorText(AColor: TSimpleColor; const AText: string; AColoured: Boolean): string;

{ Write AText in AColor to standard output, or to standard error when
  AToStdErr; coloured only when that stream is a terminal. }
procedure WriteColor(AColor: TSimpleColor; const AText: string; AToStdErr: Boolean = False);

function StdOutIsConsole(): Boolean;
function StdErrIsConsole(): Boolean;

{ AMode for 'auto', 'always' or 'never' (any case); False for anything
  else. }
function ColorModeFromString(const AValue: string; out AMode: TColorMode): Boolean;

{ Whether output is coloured in AMode, on a stream that is (AIsTerminal) or
  is not a terminal, with ANoColor the value of NO_COLOR.  always wins over
  NO_COLOR; an empty NO_COLOR counts as unset. }
function ShouldColor(AMode: TColorMode; AIsTerminal: Boolean; const ANoColor: string): Boolean;

{ The colour mode WriteColor uses (default: cmAuto). }
procedure SetColorMode(AMode: TColorMode);
function GetColorMode(): TColorMode;

implementation

const
  ESC = #27;
  StdOutHandle = 1;

var
  { -1 until asked; then 0 or 1 }
  GStdOutIsConsole: Int = -1;
  GStdErrIsConsole: Int = -1;
  GColorMode: TColorMode = cmAuto;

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
    Write(StdErr, ColorText(AColor, AText,
      ShouldColor(GColorMode, StdErrIsConsole(), GetEnvironmentVariable('NO_COLOR'))))
  else
    Write(ColorText(AColor, AText,
      ShouldColor(GColorMode, StdOutIsConsole(), GetEnvironmentVariable('NO_COLOR'))));
end;

function ColorModeFromString(const AValue: string; out AMode: TColorMode): Boolean;
var
  Value: string;
begin
  Value := LowerCase(AValue);
  Result := True;
  AMode := cmAuto;
  if Value = 'always' then
    AMode := cmAlways
  else if Value = 'never' then
    AMode := cmNever
  else if Value <> 'auto' then
    Result := False;
end;

function ShouldColor(AMode: TColorMode; AIsTerminal: Boolean; const ANoColor: string): Boolean;
begin
  case AMode of
    cmAlways: Result := True;
    cmNever: Result := False;
  else
    Result := AIsTerminal and (ANoColor = '');
  end;
end;

procedure SetColorMode(AMode: TColorMode);
begin
  GColorMode := AMode;
end;

function GetColorMode(): TColorMode;
begin
  Result := GColorMode;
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
