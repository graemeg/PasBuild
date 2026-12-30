{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Compiler.Backend;

interface

{ Abstract compiler backend.

  Each concrete backend translates PasBuild's logical build parameters into
  the command-line syntax of a specific Pascal compiler.  Flag methods return
  an empty string when a concept is not applicable to that backend; callers
  skip empty results. }

type
  TCompilerBackend = class
  private
    FExecutable: string;
    FNoIncremental: Boolean;
    FFound: Boolean;
  public
    constructor Create(const AExecutable: string);
    property Executable: string read FExecutable;

    { False when the executable could not be started (not installed, or
      not on the PATH): a build then stops with an error naming it, and
      the version and target queries give their defaults.  Default True. }
    property Found: Boolean read FFound write FFound;

    { Set from the --no-incremental CLI flag.  Backends that have no notion of
      incremental compilation (e.g. FPC) ignore it. }
    property NoIncremental: Boolean read FNoIncremental write FNoIncremental;

    { Flag emitted when NoIncremental is set; '' when not applicable. }
    function IncrementalFlag: string; virtual;

    { True when the compiler may need a dependency's sources, not only its
      compiled units: it reuses a compiled unit only while that unit is
      valid for it and rebuilds the rest from source.  The dependency's
      source directories must then be on the unit path too (after its
      units), and an installed artifact must carry them.  Default False
      (FPC links the compiled units). }
    function CompilesDependenciesFromSource: Boolean; virtual;

    { Flag that compiles units without running the linker; used for library
      builds, whose generated bootstrap program exists only to pull every
      unit into the compile.  '' when the backend has no such flag. }
    function SkipLinkFlag: string; virtual;

    { Flag that analyses the sources and reports problems without generating
      code (the check goal).  '' when the compiler has no such mode. }
    function CheckFlag: string; virtual;

    { Flag that has the compiler list in AFile what it read, looked for and
      wrote (see PasBuild.UpToDate).  '' when it cannot: every build then
      compiles. }
    function InputListFlag(const AFile: string): string; virtual;

    { Display name reported in version output and log messages. }
    function Name: string; virtual; abstract;

    { Compiler probing — called once at startup. }
    function GetVersion: string; virtual; abstract;
    function GetTargetCPU: string; virtual; abstract;
    function GetTargetOS: string; virtual; abstract;

    { Command construction.
      All path arguments are unquoted; each backend quotes as required.
      Methods return '' when the concept is unsupported by the backend. }

    { Executable plus fixed base flags (e.g. '-Mobjfpc -O1'). }
    function BaseCommand: string; virtual; abstract;

    { Flag for the main source file. }
    function SourceFlag(const APath: string): string; virtual; abstract;

    { Combined output directory and executable name flags. }
    function OutputFlags(const AOutputDir, AExeName: string): string; virtual; abstract;

    { Flag for the compiled-unit output directory (PPU cache). }
    function UnitOutputDirFlag(const APath: string): string; virtual; abstract;

    { Flag for a unit search path (repeatable). }
    function UnitPathFlag(const APath: string): string; virtual; abstract;

    { Flag for an include file search path (repeatable). }
    function IncludePathFlag(const APath: string): string; virtual; abstract;

    { Flag for a conditional compilation define (repeatable). }
    function DefineFlag(const ADefine: string): string; virtual; abstract;

    { Pass-through for a raw compiler option string; return '' to suppress. }
    function ExtraOptionFlag(const AOption: string): string; virtual; abstract;
  end;

{ The CPU and OS PasBuild itself was built for, in FPC's names
  ('x86_64', 'aarch64'; 'linux', 'freebsd', 'darwin', 'win64'). }
function HostTargetCPU(): string;
function HostTargetOS(): string;

implementation

function HostTargetCPU(): string;
begin
  {$IFDEF CPUAARCH64}
  Result := 'aarch64';
  {$ELSE}
  Result := 'x86_64';
  {$ENDIF}
end;

function HostTargetOS(): string;
begin
  {$IFDEF DARWIN}
  Result := 'darwin';
  {$ELSE}
  {$IFDEF FREEBSD}
  Result := 'freebsd';
  {$ELSE}
  {$IFDEF WINDOWS}
  Result := 'win64';
  {$ELSE}
  Result := 'linux';
  {$ENDIF}
  {$ENDIF}
  {$ENDIF}
end;

constructor TCompilerBackend.Create(const AExecutable: string);
begin
  inherited Create();
  FExecutable := AExecutable;
  FFound := True;
end;

function TCompilerBackend.IncrementalFlag: string;
begin
  { Default: the backend has no incremental concept, so --no-incremental is a
    no-op.  Blaise overrides this. }
  Result := '';
end;

function TCompilerBackend.CompilesDependenciesFromSource: Boolean;
begin
  Result := False;
end;

function TCompilerBackend.CheckFlag: string;
begin
  Result := '';
end;

function TCompilerBackend.SkipLinkFlag: string;
begin
  Result := '';
end;

function TCompilerBackend.InputListFlag(const AFile: string): string;
begin
  Result := '';
end;

end.
