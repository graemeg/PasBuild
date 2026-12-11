{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Compiler.Factory;

interface

uses
  Classes, Generics.Collections, PasBuild.Types, PasBuild.Compiler.Backend;

type
  { What kind of compiler an executable is: 'fpc' or 'blaise'. }
  TCompilerKindFunc = reference to function(const AExecutable: string): string;

  TCompilerBackendFactory = class
  public
    { The backend for AExecutable.  Detection: run '<exe> --help' and look
      for "Blaise" in the first line of output.  Blaise prints "Blaise
      Compiler vX.Y.Z" there; FPC does not respond to --help with that
      string, so anything else is FPC.  An executable that cannot be started
      gives a backend that is not Found, of the kind AKind ('fpc' or
      'blaise', as a project declares), else the kind its file name
      suggests ('blaise' or 'blaise.exe' is Blaise), else FPC. }
    static function CreateFromExecutable(const AExecutable: string;
      const AKind: string = ''): TCompilerBackend;
    { The compiler executable a run uses.  AExplicit (--compiler) always
      wins.  A project that declares its compilers (ADeclared) is built by
      one of them: AEnvironment (PASBUILD_COMPILER) when it is one of the
      declared kinds, else the first declared compiler, at the path
      ASettingsPaths gives for it (settings.xml) or by its name on the
      PATH.  Without a declaration: AEnvironment, else 'fpc'.  AKindOf is
      asked only about AEnvironment, and only when there is a declaration. }
    static function ChooseExecutable(const AExplicit, AEnvironment: string;
      const ADeclared: TCompilerRequirementArray;
      ASettingsPaths: TDictionary<string, string>; AKindOf: TCompilerKindFunc): string;
    { The kind of compiler AExecutable is, by running it (as
      CreateFromExecutable does). }
    static function KindOf(const AExecutable: string): string;
  end;

implementation

uses
  SysUtils,
  PasBuild.Utils,
  PasBuild.Compiler.FPC,
  PasBuild.Compiler.Blaise;

static function TCompilerBackendFactory.CreateFromExecutable(
  const AExecutable: string; const AKind: string = ''): TCompilerBackend;
var
  Output: string;
  FirstLine, Kind: string;
  P: Int;
  Started: Boolean;
begin
  TUtils.ProbeProcess(AExecutable, ['--help'], Output, Started);
  if not Started then
  begin
    Kind := LowerCase(AKind);
    if Kind = '' then
      Kind := LowerCase(ChangeFileExt(ExtractFileName(AExecutable), ''));
    if Kind = 'blaise' then
      Result := TBlaiseBackend.Create(AExecutable)
    else
      Result := TFPCBackend.Create(AExecutable);
    Result.Found := False;
    Exit;
  end;
  FirstLine := Output;
  P := Pos(LineEnding, FirstLine);
  if P >= 0 then
    FirstLine := Copy(FirstLine, 0, P);

  if Pos('Blaise', FirstLine) >= 0 then
    Result := TBlaiseBackend.Create(AExecutable)
  else
    Result := TFPCBackend.Create(AExecutable);
end;

static function TCompilerBackendFactory.ChooseExecutable(const AExplicit, AEnvironment: string;
  const ADeclared: TCompilerRequirementArray;
  ASettingsPaths: TDictionary<string, string>; AKindOf: TCompilerKindFunc): string;
var
  I: Int;
  EnvKind, Want: string;
begin
  if AExplicit <> '' then
    Exit(AExplicit);
  if Length(ADeclared) = 0 then
  begin
    if AEnvironment <> '' then
      Exit(AEnvironment);
    Exit('fpc');
  end;
  if AEnvironment <> '' then
  begin
    EnvKind := AKindOf(AEnvironment);
    for I := 0 to High(ADeclared) do
      if ADeclared[I].Name = EnvKind then
        Exit(AEnvironment);
  end;
  Want := ADeclared[0].Name;
  Result := '';
  if (ASettingsPaths = nil) or not ASettingsPaths.TryGetValue(Want, Result) or
     (Result = '') then
    Result := Want;
end;

static function TCompilerBackendFactory.KindOf(const AExecutable: string): string;
begin
  Result := LowerCase(CreateFromExecutable(AExecutable).Name());
end;

end.
