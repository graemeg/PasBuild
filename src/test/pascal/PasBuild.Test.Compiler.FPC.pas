{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Compiler.FPC;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.Compiler.Backend, PasBuild.Compiler.FPC;

type
  { The FPC backend's target names, which name repository artifacts
    (<compiler>-<cpu>-<os>-<version>). }
  TTestFPCBackendTarget = class(TTestCase)
  published
    procedure TestMissingCompilerGivesTheHostTarget;
    procedure TestMissingCompilerHasNoVersion;
  end;

implementation

const
  NoSuchCompiler = 'pasbuild-no-such-compiler-xyz';

{ With no compiler to ask, the shell's "not found" message must not become
  the target name (it did on Windows, where cmd.exe reports it on the
  output PasBuild captures): FPC compiles for the host unless told
  otherwise, so the host's names are the answer. }
procedure TTestFPCBackendTarget.TestMissingCompilerGivesTheHostTarget;
var
  B: TFPCBackend;
begin
  B := TFPCBackend.Create(NoSuchCompiler);
  try
    AssertEquals('cpu', HostTargetCPU(), B.GetTargetCPU());
    AssertEquals('os', HostTargetOS(), B.GetTargetOS());
  finally
    B.Free();
  end;
end;

procedure TTestFPCBackendTarget.TestMissingCompilerHasNoVersion;
var
  B: TFPCBackend;
begin
  B := TFPCBackend.Create(NoSuchCompiler);
  try
    AssertEquals('', B.GetVersion());
  finally
    B.Free();
  end;
end;

initialization
  RegisterTest(TTestFPCBackendTarget);

end.
