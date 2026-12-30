{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Compiler.Blaise;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.Compiler.Blaise;

type
  { The Blaise backend's compiler identity, which names repository
    artifacts (<compiler>-<cpu>-<os>-<version>). }
  TTestBlaiseBackendIdentity = class(TTestCase)
  published
    procedure TestVersionFromBannerTakesTheVersionNumber;
    procedure TestVersionFromBannerWithoutVersionHasNoSpaces;
    procedure TestTargetIsTheHost;
    procedure TestSourceDirectoryIsSearchedFirst;
    procedure TestDefinesReachTheCompiler;
    procedure TestOnlyLongOptionsReachTheCompiler;
    procedure TestSkipLinkFlagNeedsACompilerThatHasIt;
    procedure TestNoIncrementalHasNoSkipLinkFlag;
    procedure TestInputListFlagNeedsACompilerThatHasIt;
  end;

implementation

type
  { A Blaise backend with a given --help output, and no compiler binary. }
  THelpBlaiseBackend = class(TBlaiseBackend)
  protected
    function ReadHelp(out AText: string): Boolean; override;
  public
    Help: string;
    Reads: Int;
  end;

function THelpBlaiseBackend.ReadHelp(out AText: string): Boolean;
begin
  Reads := Reads + 1;
  AText := Help;
  Result := Help <> '';
end;

procedure TTestBlaiseBackendIdentity.TestVersionFromBannerTakesTheVersionNumber;
begin
  AssertEquals('0.16.0-SNAPSHOT',
    TBlaiseBackend.VersionFromBanner('Blaise Compiler v0.16.0-SNAPSHOT'));
  AssertEquals('0.15.0', TBlaiseBackend.VersionFromBanner('Blaise Compiler v0.15.0'));
  AssertEquals('trailing text ignored', '1.2.3',
    TBlaiseBackend.VersionFromBanner('  Blaise Compiler v1.2.3 (abc123)  '));
end;

procedure TTestBlaiseBackendIdentity.TestVersionFromBannerWithoutVersionHasNoSpaces;
begin
  AssertEquals('Blaise-Compiler', TBlaiseBackend.VersionFromBanner('Blaise Compiler'));
end;

{ Blaise compiles for the machine it runs on, as PasBuild does; the names
  match FPC's, so artifacts of both compilers sort alike. }
procedure TTestBlaiseBackendIdentity.TestTargetIsTheHost;
const
  { FPC's names for the machine this test runs on }
  {$IFDEF CPUAARCH64}
  ExpectedCPU = 'aarch64';
  {$ELSE}
  ExpectedCPU = 'x86_64';
  {$ENDIF}
  {$IFDEF DARWIN}
  ExpectedOS = 'darwin';
  {$ELSE}
  {$IFDEF FREEBSD}
  ExpectedOS = 'freebsd';
  {$ELSE}
  {$IFDEF WINDOWS}
  ExpectedOS = 'win64';
  {$ELSE}
  ExpectedOS = 'linux';
  {$ENDIF}
  {$ENDIF}
  {$ENDIF}
var
  B: TBlaiseBackend;
begin
  B := TBlaiseBackend.Create('blaise');
  try
    AssertEquals('cpu', ExpectedCPU, B.GetTargetCPU());
    AssertEquals('os', ExpectedOS, B.GetTargetOS());
  finally
    B.Free();
  end;
end;

{ FPC looks for units in the program's own directory before the -Fu paths;
  Blaise searches only its --unit-path list, in order.  A test program
  whose units share names with files in the main sources (PasBuild's own
  src/main/pascal/PasBuild.Test.*.pas) must find its own. }
procedure TTestBlaiseBackendIdentity.TestSourceDirectoryIsSearchedFirst;
var
  B: TBlaiseBackend;
begin
  B := TBlaiseBackend.Create('blaise');
  try
    AssertEquals('--source src/test/pascal/TestRunner.pas --unit-path src/test/pascal',
      B.SourceFlag('src/test/pascal/TestRunner.pas'));
    AssertEquals('no directory, no extra path', '--source Main.pas',
      B.SourceFlag('Main.pas'));
  finally
    B.Free();
  end;
end;

{ <define> entries (project and profile) become --define options: Blaise
  has them, so dropping them left a project's conditional code silently
  switched off. }
procedure TTestBlaiseBackendIdentity.TestDefinesReachTheCompiler;
var
  B: TBlaiseBackend;
begin
  B := TBlaiseBackend.Create('blaise');
  try
    AssertEquals('--define DEBUG', B.DefineFlag('DEBUG'));
  finally
    B.Free();
  end;
end;

{ FPC's single-dash options (an FPC-era profile) are not Blaise's; Blaise's
  own long options pass through. }
procedure TTestBlaiseBackendIdentity.TestOnlyLongOptionsReachTheCompiler;
var
  B: TBlaiseBackend;
begin
  B := TBlaiseBackend.Create('blaise');
  try
    AssertEquals('--debug-opdf', B.ExtraOptionFlag('--debug-opdf'));
    AssertEquals('', B.ExtraOptionFlag('-O3'));
  finally
    B.Free();
  end;
end;

{ A library's bootstrap program need not be linked.  Compilers before
  --no-link reject the option, so it is only passed to one that lists it. }
procedure TTestBlaiseBackendIdentity.TestSkipLinkFlagNeedsACompilerThatHasIt;
var
  B: THelpBlaiseBackend;
begin
  B := THelpBlaiseBackend.Create('blaise');
  B.Help := 'Blaise Compiler v0.18.0' + LineEnding +
    '  --no-link         Write the units'' .o files only';
  AssertEquals('--no-link', B.SkipLinkFlag());
  AssertEquals('0.18.0', B.GetVersion());
  AssertEquals('the compiler is asked once', 1, B.Reads);

  B := THelpBlaiseBackend.Create('blaise');
  B.Help := 'Blaise Compiler v0.17.0' + LineEnding +
    '  --no-incremental  Disable per-unit .o emission';
  AssertEquals('an older compiler', '', B.SkipLinkFlag());

  B := THelpBlaiseBackend.Create('blaise');
  AssertEquals('no compiler', '', B.SkipLinkFlag());
  AssertEquals('no compiler, no version', '', B.GetVersion());
end;

{ Such a build writes no units, so there is nothing to stop after. }
procedure TTestBlaiseBackendIdentity.TestNoIncrementalHasNoSkipLinkFlag;
var
  B: THelpBlaiseBackend;
begin
  B := THelpBlaiseBackend.Create('blaise');
  B.Help := 'Blaise Compiler v0.18.0' + LineEnding + '  --no-link  x';
  B.NoIncremental := True;
  AssertEquals('', B.SkipLinkFlag());
end;

{ Likewise; and --no-incremental asks for a full build. }
procedure TTestBlaiseBackendIdentity.TestInputListFlagNeedsACompilerThatHasIt;
var
  B: THelpBlaiseBackend;
begin
  B := THelpBlaiseBackend.Create('blaise');
  B.Help := 'Blaise Compiler v0.18.0' + LineEnding + '  --emit-deps <file>  x';
  AssertEquals('--emit-deps a.deps', B.InputListFlag('a.deps'));
  B.NoIncremental := True;
  AssertEquals('', B.InputListFlag('a.deps'));

  B := THelpBlaiseBackend.Create('blaise');
  B.Help := 'Blaise Compiler v0.17.0' + LineEnding + '  --emit-xref <file>  x';
  AssertEquals('an older compiler', '', B.InputListFlag('a.deps'));
end;

initialization
  RegisterTest(TTestBlaiseBackendIdentity);

end.
