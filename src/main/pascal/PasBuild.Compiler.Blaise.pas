{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Compiler.Blaise;

interface

uses
  StrUtils,
  PasBuild.Compiler.Backend;

type
  TBlaiseBackend = class(TCompilerBackend)
  private
    FHelp: string;
    FHelpRead: Boolean;
    FHelpGiven: Boolean;
    { The output of 'blaise --help', read once; False when the compiler did
      not give it. }
    function GetHelp(out AText: string): Boolean;
  protected
    { Runs 'blaise --help'. }
    function ReadHelp(out AText: string): Boolean; virtual;
  public
    { The version in 'blaise --help''s first line ("Blaise Compiler
      v0.16.0-SNAPSHOT" -> '0.16.0-SNAPSHOT').  It names repository
      artifacts, so a line without a version comes back without spaces. }
    static function VersionFromBanner(const ALine: string): string;
    function Name: string; override;
    function GetVersion: string; override;
    function GetTargetCPU: string; override;
    function GetTargetOS: string; override;
    function BaseCommand: string; override;
    function SourceFlag(const APath: string): string; override;
    function OutputFlags(const AOutputDir, AExeName: string): string; override;
    function UnitOutputDirFlag(const APath: string): string; override;
    function UnitPathFlag(const APath: string): string; override;
    function IncludePathFlag(const APath: string): string; override;
    function DefineFlag(const ADefine: string): string; override;
    function ExtraOptionFlag(const AOption: string): string; override;
    function IncrementalFlag: string; override;
    function SkipLinkFlag: string; override;
    function CheckFlag: string; override;
    function InputListFlag(const AFile: string): string; override;
    function CompilesDependenciesFromSource: Boolean; override;
  end;

implementation

uses
  Classes, SysUtils, PasBuild.Utils;

function TBlaiseBackend.Name: string;
begin
  Result := 'Blaise';
end;

function TBlaiseBackend.ReadHelp(out AText: string): Boolean;
var
  Started: Boolean;
begin
  Result := TUtils.ProbeProcess(Executable, ['--help'], AText, Started) = 0;
end;

function TBlaiseBackend.GetHelp(out AText: string): Boolean;
begin
  if not FHelpRead then
  begin
    FHelpGiven := ReadHelp(FHelp);
    FHelpRead := True;
  end;
  AText := FHelp;
  Result := FHelpGiven;
end;

function TBlaiseBackend.GetVersion: string;
var
  Output: string;
  Lines: TStringList;
begin
  { 'blaise --help' prints "Blaise Compiler vX.Y.Z" on the first line. }
  if not GetHelp(Output) then
  begin
    Result := '';
    Exit;
  end;
  Lines := TStringList.Create();
  try
    Lines.Text := Output;
    if Lines.Count > 0 then
      Result := VersionFromBanner(Lines[0])
    else
      Result := 'unknown';
  finally
    Lines.Free();
  end;
end;

static function TBlaiseBackend.VersionFromBanner(const ALine: string): string;
var
  S: string;
  P, E: Int;
begin
  S := Trim(ALine);
  { The version follows ' v' and runs to the next space. }
  P := Pos(' v', S);
  if (P >= 0) and (P + 2 < Length(S)) and (S[P + 2] >= Ord('0')) and (S[P + 2] <= Ord('9')) then
  begin
    S := Copy(S, P + 2, Length(S) - P - 2);
    E := Pos(' ', S);
    if E >= 0 then
      S := Copy(S, 0, E);
    Result := S;
  end
  else
    Result := ReplaceAll(S, ' ', '-');
end;

{ Blaise compiles for the machine it runs on (PasBuild passes no
  --target), which is the machine PasBuild runs on.  The names are FPC's,
  as the FPC backend reports them. }
function TBlaiseBackend.GetTargetCPU: string;
begin
  Result := HostTargetCPU();
end;

function TBlaiseBackend.GetTargetOS: string;
begin
  Result := HostTargetOS();
end;

function TBlaiseBackend.BaseCommand: string;
begin
  Result := Executable;
end;

function TBlaiseBackend.SourceFlag(const APath: string): string;
var
  Dir: string;
begin
  Result := '--source ' + APath;
  { FPC searches the program's own directory before any -Fu path; Blaise
    searches only --unit-path, in order.  Naming the directory here, ahead of
    the unit paths that follow, keeps FPC's lookup order. }
  Dir := ExcludeTrailingPathDelimiter(ExtractFilePath(APath));
  if Dir <> '' then
    Result := Result + ' --unit-path ' + Dir;
end;

function TBlaiseBackend.OutputFlags(const AOutputDir, AExeName: string): string;
begin
  if AExeName <> '' then
    Result := '--output ' + IncludeTrailingPathDelimiter(AOutputDir) + AExeName
  else
    Result := '';
end;

function TBlaiseBackend.UnitOutputDirFlag(const APath: string): string;
begin
  { No incremental build means no *.o cache is produced, so the cache path is
    meaningless — suppress it. }
  if NoIncremental then
    Result := ''
  else
    Result := '--unit-cache ' + APath;
end;

function TBlaiseBackend.UnitPathFlag(const APath: string): string;
begin
  Result := '--unit-path ' + APath;
end;

function TBlaiseBackend.IncludePathFlag(const APath: string): string;
begin
  Result := '';  { Blaise does not yet support include file search paths. }
end;

function TBlaiseBackend.DefineFlag(const ADefine: string): string;
begin
  Result := '--define ' + ADefine;
end;

function TBlaiseBackend.ExtraOptionFlag(const AOption: string): string;
begin
  { Forward Blaise long options (e.g. '--backend native') verbatim so
    project.xml <compilerOptions> can steer the Blaise compiler.
    Single-dash options are FPC-specific (debug/release profiles) and
    stay swallowed — Blaise does not understand them. }
  if Copy(AOption, 0, 2) = '--' then
    Result := AOption
  else
    Result := '';
end;

function TBlaiseBackend.SkipLinkFlag: string;
var
  Help: string;
begin
  { Compilers before --no-link reject it, so it must be in their help.  A
    --no-incremental build writes no units to stop after. }
  Result := '';
  if NoIncremental or not GetHelp(Help) then
    Exit;
  if Pos(' --no-link ', Help) >= 0 then
    Result := '--no-link';
end;

function TBlaiseBackend.InputListFlag(const AFile: string): string;
var
  Help: string;
begin
  { As for --no-link.  --no-incremental asks for everything to be compiled. }
  Result := '';
  if NoIncremental or not GetHelp(Help) then
    Exit;
  if Pos(' --emit-deps ', Help) >= 0 then
    Result := '--emit-deps ' + AFile;
end;

function TBlaiseBackend.CheckFlag: string;
begin
  Result := '--check';
end;

function TBlaiseBackend.IncrementalFlag: string;
begin
  { Blaise defaults to incremental builds (per-unit *.o files).  When the user
    opts out, emit --no-incremental so no *.o files are generated. }
  if NoIncremental then
    Result := '--no-incremental'
  else
    Result := '';
end;

function TBlaiseBackend.CompilesDependenciesFromSource: Boolean;
begin
  { Blaise reuses a compiled unit (*.o, with its interface embedded) only
    when the same compiler binary wrote it and nothing it depends on has been
    rebuilt since; otherwise it recompiles the unit from source, and without
    the source it cannot build at all.  A --no-incremental build leaves no
    *.o files.  So a dependency's sources must be reachable as well. }
  Result := True;
end;

end.
