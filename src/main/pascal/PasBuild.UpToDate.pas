{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.UpToDate;

{ Whether a compilation has to be done again.  A build stamp records what the
  last one depended on: the settings PasBuild gave it, and the list the
  compiler wrote of what it read, looked for and wrote (Blaise's --emit-deps).
  While none of that has changed the result would be the same.

  Whatever cannot be read or understood is a reason to compile, never an
  error.  See docs/up-to-date-builds-design.adoc. }

interface

uses
  Classes, Generics.Collections;

type
  TBuildStamp = class
  private
    static var GSkipUpToDate: Boolean;
    static var GForce: Boolean;
    static var GVerify: Boolean;
  private   { ends the static section }
    FStampFile: string;
    FNewFile: string;
    FListFile: string;
    { name=hash of the value }
    FSettings: TStringList;
    { The file system's time when the compilation started, in milliseconds }
    FStarted: Int64;
    { path=hash of the files the last compilation used or wrote; nil when
      they are not to be compared }
    FExpected: TDictionary<string, string>;
    function ReasonIn(ALines: TStringList; out ARehashed: Boolean): string;
    function StampText(): string;
    procedure Store(const AText: string);
    procedure Refresh(ALines: TStringList);
  public
    { AStatusDir is the goal's status directory. }
    constructor Create(const AStatusDir: string);
    { Something the result depends on that the compiler does not report.
      AName reads as the subject of "... has changed". }
    procedure Describe(const AName, AValue: string);
    { Why the compilation has to be done; '' when it is up to date. }
    function ReasonToCompile(): string;
    { Delete the record of the last compilation. }
    procedure Forget();
    { Call before the compiler runs: forgets the last compilation, so that
      one that fails or is interrupted leaves nothing. }
    procedure Starting();
    { Call after the compiler succeeded.  False when nothing could be
      recorded, as when a source was saved during the compilation. }
    function Finished(): Boolean;
    { Compilation that was found up to date is done all the same, to see that
      it gives the same files: call Expect before Starting. }
    procedure Expect();
    { After the compiler succeeded, before Finished: the first file that came
      out different, '' when none did or none was expected. }
    function Unexpected(): string;
    { Where the compiler has to write its list. }
    property ListFile: string read FListFile;
    { --skip-up-to-date: compile only what is not up to date. }
    static property SkipUpToDate: Boolean read GSkipUpToDate write GSkipUpToDate;
    { --force: compile everything, and record it. }
    static property Force: Boolean read GForce write GForce;
    { --verify-up-to-date: compile what is up to date, and fail when that
      gives another result. }
    static property Verify: Boolean read GVerify write GVerify;
  end;

{ FNV-1a 64 as 16 hexadecimal digits, as Blaise's list has it. }
function HashBytes(const AContent: string): string;
{ The hash of the names in ADir ending in .pas or .o, as in Blaise's list. }
function HashOfUnitNames(const ADir: string): string;

implementation

uses
  SysUtils, StrUtils, IO.Files, PasBuild.Utils;

const
  StampHeader = 'pasbuild-stamp'#9'1';
  Absent = '-';
  { File systems store times to within two seconds.  A file changed more
    recently than this can change again and keep its time. }
  TimeGrain = 2000;

function Fnv1a64(const AContent: string): UInt64;
var
  B: Byte;
  Prime: UInt64;
begin
  Result := (UInt64($cbf29ce4) shl 32) or UInt64($84222325);
  Prime := (UInt64($00000100) shl 32) or UInt64($000001b3);
  for B in AContent do
  begin
    Result := Result xor UInt64(B);
    Result := Result * Prime;
  end;
end;

function HexOf(AValue: UInt64): string;
var
  I, Digit: Int;
begin
  Result := '';
  for I := 15 downto 0 do
  begin
    Digit := Int((AValue shr (I * 4)) and $f);
    if Digit < 10 then
      Result := Result + Chr(Ord('0') + Digit)
    else
      Result := Result + Chr(Ord('a') + Digit - 10);
  end;
end;

function HashBytes(const AContent: string): string;
begin
  Result := HexOf(Fnv1a64(AContent));
end;

function HashOfUnitNames(const ADir: string): string;
var
  Names: TStringList;
  Name, Ext: string;
  Sum: UInt64;
begin
  if not DirectoryExists(ADir) then
    Exit(Absent);
  Sum := 0;
  Names := TStringList.Create();
  Names.Text := ListDir(ADir);
  for Name in Names do
  begin
    Ext := LowerCase(ExtractFileExt(Name));
    if (Ext = '.pas') or (Ext = '.o') then
      Sum := Sum + Fnv1a64(Name);
  end;
  Result := HexOf(Sum);
end;

function HashOfVariable(const AName: string): string;
var
  Value: string;
begin
  Value := GetEnvironmentVariable(AName);
  if Value = '' then
    Result := Absent
  else
    Result := HashBytes(Value);
end;

{ ALine's first ACount tab-separated fields and, last, all the rest.  False
  when it has fewer. }
function SplitFields(const ALine: string; ACount: Int; out AFields: TStringList): Boolean;
var
  Rest: string;
  I, P: Int;
begin
  AFields := TStringList.Create();
  Rest := ALine;
  for I := 0 to ACount - 1 do
  begin
    P := Pos(#9, Rest);
    if P < 0 then
      Exit(False);
    AFields.Add(Copy(Rest, 0, P));
    Rest := Copy(Rest, P + 1, Length(Rest) - P - 1);
  end;
  AFields.Add(Rest);
  Result := Rest <> '';
end;

{ APath as a message names it: relative to the project where it can be. }
function Shown(const APath: string): string;
var
  Base: string;
begin
  Base := IncludeTrailingPathDelimiter(TUtils.CurrentDir());
  if (Pos(Base, APath) = 0) and (Length(APath) > Length(Base)) then
    Result := Copy(APath, Length(Base), Length(APath) - Length(Base))
  else
    Result := APath;
end;

{ TBuildStamp }

constructor TBuildStamp.Create(const AStatusDir: string);
begin
  inherited Create();
  FStampFile := IncludeTrailingPathDelimiter(AStatusDir) + 'build.stamp';
  FNewFile := FStampFile + '.new';
  FListFile := IncludeTrailingPathDelimiter(AStatusDir) + 'build.deps';
  FSettings := TStringList.Create();
end;

procedure TBuildStamp.Describe(const AName, AValue: string);
begin
  FSettings.Add('set'#9 + HashBytes(AValue) + #9 + AName);
end;

function TBuildStamp.ReasonToCompile(): string;
var
  Lines: TStringList;
  Rehashed: Boolean;
begin
  if not FileExists(FStampFile) then
    Exit('no record of an earlier build');
  try
    Lines := TStringList.Create();
    Lines.Text := ReadFile(FStampFile);
    Result := ReasonIn(Lines, Rehashed);
  except
    on E: Exception do
      Exit('the record of the earlier build cannot be read');
  end;
  if (Result = '') and Rehashed then
    Refresh(Lines);
end;

function TBuildStamp.ReasonIn(ALines: TStringList; out ARehashed: Boolean): string;
var
  F: TStringList;
  Kind, Path: string;
  I: Int;
begin
  ARehashed := False;
  if (ALines.Count <= FSettings.Count) or (ALines[0] <> StampHeader) then
    Exit('the earlier build was recorded by another version of PasBuild');
  for I := 0 to FSettings.Count - 1 do
    if ALines[I + 1] <> FSettings[I] then
    begin
      SplitFields(FSettings[I], 2, F);
      Exit(F[2] + ' has changed');
    end;

  for I := FSettings.Count + 1 to ALines.Count - 1 do
  begin
    Kind := Copy(ALines[I], 0, Pos(#9, ALines[I]));
    if (Kind = 'in') or (Kind = 'out') then
    begin
      if not SplitFields(ALines[I], 4, F) then
        Exit('the record of the earlier build cannot be read');
      Path := F[4];
      if not FileExists(Path) then
        Exit(Shown(Path) + ' is missing');
      if IntToStr(FileSize(Path)) <> F[2] then
        Exit(Shown(Path) + ' has changed');
      if IntToStr(GetModifiedMillis(Path)) <> F[3] then
      begin
        if (Kind = 'out') or (HashBytes(ReadFile(Path)) <> F[1]) then
          Exit(Shown(Path) + ' has changed');
        ARehashed := True;
      end;
    end
    else
    begin
      if not SplitFields(ALines[I], 2, F) then
        Exit('the record of the earlier build cannot be read');
      Path := F[2];
      if Kind = 'absent' then
      begin
        if FileExists(Path) then
          Exit(Shown(Path) + ' is new');
      end
      else if Kind = 'dir' then
      begin
        if HashOfUnitNames(Path) <> F[1] then
          Exit('units were added to or removed from ' + Shown(Path));
      end
      else if Kind = 'env' then
      begin
        if HashOfVariable(Path) <> F[1] then
          Exit('the environment variable ' + Path + ' has changed');
      end
      else
        Exit('the record of the earlier build cannot be read');
    end;
  end;
  Result := '';
end;

{ Every input had its content; note the times of those whose time differed,
  so that they need not be read next time. }
procedure TBuildStamp.Refresh(ALines: TStringList);
var
  F: TStringList;
  I: Int;
  Time, Now_: Int64;
begin
  try
    { The file system's clock is not always this computer's. }
    WriteFile(FNewFile, '');
    Now_ := GetModifiedMillis(FNewFile);
    for I := FSettings.Count + 1 to ALines.Count - 1 do
      if (Pos('in'#9, ALines[I]) = 0) and SplitFields(ALines[I], 4, F) then
      begin
        Time := GetModifiedMillis(F[4]);
        if (IntToStr(Time) <> F[3]) and (Time < Now_ - TimeGrain) and
           (HashBytes(ReadFile(F[4])) = F[1]) then
          ALines[I] := 'in'#9 + F[1] + #9 + F[2] + #9 + IntToStr(Time) + #9 + F[4];
      end;
    Store(ALines.Text);
  except
    on E: Exception do
      TUtils.TryDeleteFile(FNewFile);
  end;
end;

procedure TBuildStamp.Store(const AText: string);
begin
  WriteFile(FNewFile, AText);
  MovePath(FNewFile, FStampFile, True);
end;

procedure TBuildStamp.Expect();
var
  Lines, F: TStringList;
  Line: string;
begin
  FExpected := TDictionary<string, string>.Create();
  Lines := TStringList.Create();
  Lines.Text := ReadFile(FStampFile);
  for Line in Lines do
    if ((Pos('in'#9, Line) = 0) or (Pos('out'#9, Line) = 0)) and SplitFields(Line, 4, F) then
    begin
      { An input has just been found to have its recorded content. }
      if F[0] = 'in' then
        FExpected[F[4]] := F[1]
      else
        FExpected[F[4]] := HashBytes(ReadFile(F[4]));
    end;
end;

function TBuildStamp.Unexpected(): string;
var
  Lines, F: TStringList;
  Line, Path, Hash: string;
begin
  Result := '';
  if FExpected = nil then
    Exit;
  for Path in FExpected.Keys() do
  begin
    if not FileExists(Path) or (HashBytes(ReadFile(Path)) <> FExpected[Path]) then
      Exit(Shown(Path));
  end;
  if not FileExists(FListFile) then
    Exit;
  Lines := TStringList.Create();
  Lines.Text := ReadFile(FListFile);
  for Line in Lines do
    if (Pos('out'#9, Line) = 0) and SplitFields(Line, 2, F) and
       not FExpected.TryGetValue(F[2], Hash) then
      Exit(Shown(F[2]));
end;

procedure TBuildStamp.Forget();
begin
  TUtils.TryDeleteFile(FStampFile);
  TUtils.TryDeleteFile(FListFile);
end;

procedure TBuildStamp.Starting();
begin
  Forget();
  { As in Refresh.  Without it every input counts as changed just now. }
  FStarted := 0;
  try
    WriteFile(FNewFile, '');
    FStarted := GetModifiedMillis(FNewFile);
  except
    on E: Exception do
      FStarted := 0;
  end;
end;

function TBuildStamp.Finished(): Boolean;
var
  Text: string;
begin
  Result := False;
  try
    if FileExists(FListFile) then
    begin
      Text := StampText();
      if Text <> '' then
      begin
        Store(Text);
        Result := True;
      end;
    end;
  except
    on E: Exception do
      Result := False;
  end;
  TUtils.TryDeleteFile(FListFile);
  TUtils.TryDeleteFile(FNewFile);
end;

{ The compiler's list with the sizes and times of the files; '' when the
  result cannot be recorded. }
function TBuildStamp.StampText(): string;
var
  List, Lines: TStringList;
  F: TStringList;
  Line, Kind, Path: string;
  Size, Time, Written: Int64;
  Inputs: Int;
begin
  Result := '';
  Inputs := 0;
  Written := GetModifiedMillis(FListFile);
  List := TStringList.Create();
  List.Text := ReadFile(FListFile);
  Lines := TStringList.Create();
  Lines.Add(StampHeader);
  for Line in FSettings do
    Lines.Add(Line);

  for Line in List do
  begin
    if not SplitFields(Line, 2, F) then
      Exit;
    Kind := F[0];
    Path := F[2];
    if (Kind = 'absent') or (Kind = 'dir') or (Kind = 'env') then
      Lines.Add(Line)
    else if (Kind = 'in') or (Kind = 'out') then
    begin
      { The time is taken before the content is read: a file saved in
        between then has another time. }
      Time := GetModifiedMillis(Path);
      Size := FileSize(Path);
      if (Time < 0) or (Size < 0) then
        Exit;
      if Kind = 'in' then
      begin
        Inc(Inputs);
        { 'changed': read twice, with different content }
        if Length(F[1]) <> 16 then
          Exit;
        { Saved since the compiler read it? }
        if (Time >= FStarted - TimeGrain) and (HashBytes(ReadFile(Path)) <> F[1]) then
          Exit;
        { It could be saved again and keep this time: record none, so that
          the content is compared. }
        if Time >= Written - TimeGrain then
          Time := 0;
      end;
      Lines.Add(Kind + #9 + F[1] + #9 + IntToStr(Size) + #9 + IntToStr(Time) + #9 + Path);
    end
    else
      Exit;
  end;
  if Inputs > 0 then
    Result := Lines.Text;
end;

end.
