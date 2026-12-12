{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

{
  Parallel reactor builds: how many modules are built at once (-T,
  <threads>), and which module may start next.

  A thread count is written as Maven's -T takes it: a whole number N, or
  xC for x times the number of CPU cores (0.5C, 1C, 1.5C), rounded down and
  never below one.
}

unit PasBuild.Reactor.Parallel;

interface

uses
  Classes, SysUtils, Generics.Collections;

type
  TScheduledState = (ssPending, ssRunning, ssSucceeded, ssFailed);

  { Which module of a reactor build may start next.  Modules are added in
    build order, each with the modules it depends on; one becomes ready
    once every one of those that is part of this build has succeeded.  The
    first failure stops the build: no further module starts, while the
    running ones finish. }
  TReactorScheduler = class
  private
    FNames: TStringList;
    FDependencies: TList<TStringList>;
    FStates: TList<TScheduledState>;
    FStopped: Boolean;
    function IsReady(AIndex: Int): Boolean;
  public
    constructor Create;
    procedure AddModule(const AName: string; ADependencies: TStringList);
    { The first module, in build order, that is ready: it is then running.
      False when none is (or the build has stopped). }
    function TakeNext(out AName: string): Boolean;
    { AName, which was running, has been built (ASucceeded) or failed. }
    procedure Finish(const AName: string; ASucceeded: Boolean);
    { Start no further module. }
    procedure Stop();
    function RunningCount(): Int;
    { Nothing is running and nothing more can start. }
    function IsDone(): Boolean;
    { The modules that never started, in build order; the caller frees it. }
    function NotStarted(): TStringList;
    function ModuleCount(): Int;
  end;

{ The number of modules ASpec (N or xC) builds at once on a machine with
  ACpuCount cores.  False when ASpec is not a positive N or xC. }
function ParseThreadSpec(const ASpec: string; ACpuCount: Int; out AThreads: Int): Boolean;

{ The thread count of a build: AOption (-T) when given, else AProject
  (<threads>), else 1.  Both have been validated already. }
function ResolveThreadCount(const AOption, AProject: string; ACpuCount: Int): Int;

{ The number of CPU cores of this machine (at least 1). }
function CpuCount(): Int;

implementation

{$IFDEF UNIX}
uses
  runtime.thread;   { GetCPUCount: sysconf, POSIX only }
{$ENDIF}

function IsDigit(C: Byte): Boolean;
begin
  Result := (C >= Ord('0')) and (C <= Ord('9'));
end;

function ParseThreadSpec(const ASpec: string; ACpuCount: Int; out AThreads: Int): Boolean;
var
  I, Len: Int;
  Whole, Fraction, Scale: Int64;
  HasDot: Boolean;
begin
  AThreads := 1;
  Result := False;
  Len := Length(ASpec);
  if Len = 0 then
    Exit;

  { A whole number }
  if (ASpec[Len - 1] <> Ord('C')) and (ASpec[Len - 1] <> Ord('c')) then
  begin
    Whole := 0;
    for I := 0 to Len - 1 do
    begin
      if not IsDigit(ASpec[I]) then
        Exit;
      Whole := Whole * 10 + (ASpec[I] - Ord('0'));
      if Whole > 100000 then
        Exit;
    end;
    if Whole < 1 then
      Exit;
    AThreads := Int(Whole);
    Exit(True);
  end;

  { xC: digits, optionally a dot and more digits, then C.  Counted in whole
    numbers (x = Whole + Fraction / Scale), so 0.6C on 12 cores is 7. }
  Whole := 0;
  Fraction := 0;
  Scale := 1;
  HasDot := False;
  I := 0;
  if not IsDigit(ASpec[0]) then
    Exit;
  while I < Len - 1 do
  begin
    if ASpec[I] = Ord('.') then
    begin
      if HasDot or (I + 1 >= Len - 1) then
        Exit;
      HasDot := True;
    end
    else if not IsDigit(ASpec[I]) then
      Exit
    else if HasDot then
    begin
      if Scale >= 1000000 then
        Exit;
      Fraction := Fraction * 10 + (ASpec[I] - Ord('0'));
      Scale := Scale * 10;
    end
    else
    begin
      Whole := Whole * 10 + (ASpec[I] - Ord('0'));
      if Whole > 1000 then
        Exit;
    end;
    Inc(I);
  end;
  if (Whole = 0) and (Fraction = 0) then
    Exit;
  AThreads := Int((Whole * Scale + Fraction) * ACpuCount div Scale);
  if AThreads < 1 then
    AThreads := 1;
  Result := True;
end;

function ResolveThreadCount(const AOption, AProject: string; ACpuCount: Int): Int;
begin
  Result := 1;
  if AOption <> '' then
    ParseThreadSpec(AOption, ACpuCount, Result)
  else if AProject <> '' then
    ParseThreadSpec(AProject, ACpuCount, Result);
end;

function CpuCount(): Int;
begin
  {$IFDEF UNIX}
  Result := GetCPUCount();
  {$ENDIF}
  {$IFDEF WINDOWS}
  Result := StrToIntDef(GetEnvironmentVariable('NUMBER_OF_PROCESSORS'), 1);
  {$ENDIF}
  if Result < 1 then
    Result := 1;
end;

{ TReactorScheduler }

constructor TReactorScheduler.Create;
begin
  inherited Create();
  FNames := TStringList.Create();
  FDependencies := TList<TStringList>.Create();
  FStates := TList<TScheduledState>.Create();
  FStopped := False;
end;

procedure TReactorScheduler.AddModule(const AName: string; ADependencies: TStringList);
var
  Deps: TStringList;
begin
  Deps := TStringList.Create();
  if ADependencies <> nil then
    Deps.AddStrings(ADependencies);
  FNames.Add(AName);
  FDependencies.Add(Deps);
  FStates.Add(ssPending);
end;

function TReactorScheduler.IsReady(AIndex: Int): Boolean;
var
  I, Dep: Int;
  Deps: TStringList;
begin
  Result := False;
  if FStates[AIndex] <> ssPending then
    Exit;
  Deps := FDependencies[AIndex];
  for I := 0 to Deps.Count - 1 do
  begin
    Dep := FNames.IndexOf(Deps[I]);
    { A dependency outside this build (-m) is not waited for }
    if (Dep >= 0) and (FStates[Dep] <> ssSucceeded) then
      Exit;
  end;
  Result := True;
end;

function TReactorScheduler.TakeNext(out AName: string): Boolean;
var
  I: Int;
begin
  AName := '';
  Result := False;
  if FStopped then
    Exit;
  for I := 0 to FNames.Count - 1 do
    if IsReady(I) then
    begin
      FStates[I] := ssRunning;
      AName := FNames[I];
      Exit(True);
    end;
end;

procedure TReactorScheduler.Finish(const AName: string; ASucceeded: Boolean);
var
  I: Int;
begin
  I := FNames.IndexOf(AName);
  if I < 0 then
    Exit;
  if ASucceeded then
    FStates[I] := ssSucceeded
  else
  begin
    FStates[I] := ssFailed;
    FStopped := True;
  end;
end;

procedure TReactorScheduler.Stop();
begin
  FStopped := True;
end;

function TReactorScheduler.RunningCount(): Int;
var
  I: Int;
begin
  Result := 0;
  for I := 0 to FStates.Count - 1 do
    if FStates[I] = ssRunning then
      Inc(Result);
end;

function TReactorScheduler.IsDone(): Boolean;
var
  I: Int;
begin
  if RunningCount() > 0 then
    Exit(False);
  if FStopped then
    Exit(True);
  { Nothing running: done unless a module can still start (with a cycle,
    which module discovery rejects, nothing could) }
  for I := 0 to FNames.Count - 1 do
    if IsReady(I) then
      Exit(False);
  Result := True;
end;

function TReactorScheduler.NotStarted(): TStringList;
var
  I: Int;
begin
  Result := TStringList.Create();
  for I := 0 to FNames.Count - 1 do
    if FStates[I] = ssPending then
      Result.Add(FNames[I]);
end;

function TReactorScheduler.ModuleCount(): Int;
begin
  Result := FNames.Count;
end;

end.
