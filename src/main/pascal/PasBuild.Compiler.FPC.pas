{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Compiler.FPC;

interface

uses
  PasBuild.Compiler.Backend;

type
  TFPCBackend = class(TCompilerBackend)
  public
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
    function SkipLinkFlag: string; override;
  end;

implementation

uses
  SysUtils, PasBuild.Utils;

function TFPCBackend.Name: string;
begin
  Result := 'FPC';
end;

function TFPCBackend.SkipLinkFlag: string;
begin
  // -Cn: omit the linking stage; units (.ppu/.o) are still produced
  Result := '-Cn';
end;

function TFPCBackend.GetVersion: string;
var
  Output: string;
  Started: Boolean;
  ExitCode: Int;
begin
  ExitCode := TUtils.ProbeProcess(Executable, ['-iV'], Output, Started);
  if ExitCode = 0 then
    Result := Trim(Output)
  else
    Result := '';
end;

{ What `fpc -i<AInfo>` prints, or ADefault when the compiler cannot be
  run: the output of a failed run must not become part of an artifact's
  name. }
function QueryTarget(const AExecutable, AInfo, ADefault: string): string;
var
  Output: string;
  Started: Boolean;
begin
  if TUtils.ProbeProcess(AExecutable, ['-i' + AInfo], Output, Started) = 0 then
    Result := Trim(Output)
  else
    Result := '';
  if Result = '' then
    Result := ADefault;
end;

{ FPC compiles for the host unless told otherwise, so the host's names
  stand in when there is no compiler to ask. }
function TFPCBackend.GetTargetCPU: string;
begin
  Result := QueryTarget(Executable, 'TP', HostTargetCPU());
end;

function TFPCBackend.GetTargetOS: string;
begin
  Result := QueryTarget(Executable, 'TO', HostTargetOS());
end;

function TFPCBackend.BaseCommand: string;
begin
  Result := Executable + ' -Mobjfpc -O1';
end;

function TFPCBackend.SourceFlag(const APath: string): string;
begin
  Result := APath;
end;

function TFPCBackend.OutputFlags(const AOutputDir, AExeName: string): string;
begin
  Result := '-FE' + TUtils.QuotePath(AOutputDir);
  if AExeName <> '' then
    Result := Result + ' -o' + AExeName;
end;

function TFPCBackend.UnitOutputDirFlag(const APath: string): string;
begin
  Result := '-FU' + TUtils.QuotePath(APath);
end;

function TFPCBackend.UnitPathFlag(const APath: string): string;
begin
  Result := '-Fu' + TUtils.QuotePath(APath);
end;

function TFPCBackend.IncludePathFlag(const APath: string): string;
begin
  Result := '-Fi' + TUtils.QuotePath(APath);
end;

function TFPCBackend.DefineFlag(const ADefine: string): string;
begin
  Result := '-d' + ADefine;
end;

function TFPCBackend.ExtraOptionFlag(const AOption: string): string;
begin
  Result := AOption;
end;

end.
