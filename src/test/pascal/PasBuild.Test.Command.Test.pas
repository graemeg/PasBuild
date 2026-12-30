{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Command.Test;

{ Tests for TTestCompileCommand and TTestCommand behaviour when a module
  has no test directory or test executable. Maven-compatible behaviour:
  a missing src/test/pascal/ directory is a skip (exit 0), not a failure. }

interface

uses
  Math,
  Classes, SysUtils, blaise.testing,
  PasBuild.Types,
  PasBuild.Utils,
  PasBuild.Compiler.FPC,
  PasBuild.Compiler.Blaise,
  PasBuild.Command.Compile,
  PasBuild.Command.Test;

type
  { Subclass to expose the protected BuildCompilerCommand for unit testing }
  TCompileCommandTestable = class(TCompileCommand)
  public
    function ExposedBuildCommand(const ASourcePath: string): string;
  end;

  TCheckCommandTestable = class(TCheckCommand)
  public
    function ExposedBuildCommand(const ASourcePath: string): string;
  end;

  { check: what compile compiles, analysed only -- nothing is written }
  TTestCheckCommand = class(TTestCase)
  private
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestChecksWithoutOutput;
    procedure TestNoIncrementalChangesNothing;
    procedure TestKeepsDefinesAndUnitPaths;
    procedure TestNameAndDependencies;
    procedure TestCompilerWithoutACheckModeIsAnError;
    procedure TestWarningsAreFoundInTheOutput;
  end;

  { Verify that BuildCompilerCommand handles out-of-tree ../ unit paths correctly }
  TTestCompileCommandUnitPaths = class(TTestCase)
  private
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { A path starting with ../ must be used as-is, not prefixed with sourceDirectory }
    procedure TestOutOfTreeUnitPathNotPrefixedWithSourceDir;
    { A plain relative path must still be resolved relative to sourceDirectory }
    procedure TestInTreeUnitPathPrefixedWithSourceDir;
  end;

  { A library is built by compiling a generated bootstrap program; only its
    units are needed, so the program must not be linked. Linking would make
    the library build depend on the system C libraries its units import
    (e.g. FreeType), which a consumer's remote build cannot provide via
    profiles. }
  TTestCompileCommandLibraryLinking = class(TTestCase)
  private
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
    function BuildCommand: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFPCLibrarySkipsLinking;
    procedure TestFPCApplicationIsLinked;
    procedure TestBlaiseLibraryHasNoFPCSkipLinkFlag;
  end;

  { Subclass to expose the protected BuildTestCompilerCommand for unit testing }
  TTestCompileCommandTestable = class(TTestCompileCommand)
  public
    function ExposedBuildCommand(const ATestSourcePath: string): string;
  end;

  { Verify that BuildTestCompilerCommand includes ResolvedModulePaths (-Fu flags)
    so that test compilation can find units from module dependencies. }
  TTestCompileCommandModulePaths = class(TTestCase)
  private
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { ResolvedModulePaths must appear as -Fu flags in the test compile command }
    procedure TestModuleDepPathsIncludedInTestCompileCommand;
    { Multiple ResolvedModulePaths must all appear as -Fu flags }
    procedure TestMultipleModuleDepPathsAllIncluded;
  end;

  { Blaise rebuilds a dependency's units from source whenever their *.o
    files are stale (another compiler binary, a rebuilt dependency), and
    --no-incremental leaves none at all, so the compile and
    test-compile commands must also name the dependencies' source
    directories.  FPC links the compiled units and must not get them. }
  TTestModuleSourcePaths = class(TTestCase)
  private
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestBlaiseCompileIncludesDepSourcePaths;
    procedure TestBlaiseTestCompileIncludesDepSourcePaths;
    procedure TestFPCOmitsDepSourcePaths;
  end;

  { Verify that test-compile and test skip gracefully when no test directory
    exists, matching Maven behaviour (no tests = SUCCESS, not FAILURE). }
  TTestCommandNoTestDir = class(TTestCase)
  private
    FSavedDir: string;
    FTempDir: string;
    FConfig: TProjectConfig;
    FProfileIds: TStringList;
    procedure DeleteDirTree(const ADir: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { test-compile must return 0 (skip) when src/test/pascal/ is absent }
    procedure TestTestCompileSkipsWhenNoTestDir;
    { test must return 0 (skip) when no TestRunner executable exists and
      no test directory exists (i.e. test-compile was previously skipped) }
    procedure TestTestSkipsWhenNoTestExecutable;
  end;

implementation

uses
  PasBuild.Test.Files;

{ TTestCommandNoTestDir }

procedure TTestCommandNoTestDir.DeleteDirTree(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

procedure TTestCommandNoTestDir.SetUp;
begin
  FSavedDir := GetCurrentDir();

  { Create a temporary directory that has no src/test/pascal sub-tree }
  FTempDir := GetTempDir() + 'pasbuild_test_' + IntToStr(Random(MaxInt));
  ForceDirectories(FTempDir);
  { Also create the target/ dir so commands don't fail on directory creation,
    but deliberately omit src/test/pascal. }
  ForceDirectories(FTempDir + DirectorySeparator + 'target');

  SetCurrentDir(FTempDir);

  FConfig := TProjectConfig.Create();
  FConfig.Name := 'test-module';
  FConfig.Version := '1.0.0';

  FProfileIds := TStringList.Create();
end;

procedure TTestCommandNoTestDir.TearDown;
begin
  SetCurrentDir(FSavedDir);

  FProfileIds.Free();
  FConfig.Free();

  if (FTempDir <> '') and DirectoryExists(FTempDir) then
    DeleteDirTree(FTempDir);
end;

procedure TTestCommandNoTestDir.TestTestCompileSkipsWhenNoTestDir;
var
  Cmd: TTestCompileCommand;
  ExitCode: Int;
begin
  AssertFalse('Precondition: src/test/pascal must not exist',
    DirectoryExists('src/test/pascal'));

  Cmd := TTestCompileCommand.Create(FConfig, FProfileIds);
  try
    ExitCode := Cmd.Execute();
  finally
    Cmd.Free();
  end;

  AssertEquals('test-compile should return 0 (skip) when no test dir exists', 0, ExitCode);
end;

procedure TTestCommandNoTestDir.TestTestSkipsWhenNoTestExecutable;
var
  Cmd: TTestCommand;
  ExitCode: Int;
begin
  AssertFalse('Precondition: src/test/pascal must not exist',
    DirectoryExists('src/test/pascal'));
  AssertFalse('Precondition: TestRunner must not exist',
    FileExists('target' + DirectorySeparator + 'TestRunner'));

  Cmd := TTestCommand.Create(FConfig, FProfileIds);
  try
    ExitCode := Cmd.Execute();
  finally
    Cmd.Free();
  end;

  AssertEquals('test should return 0 (skip) when no test executable exists', 0, ExitCode);
end;

{ TCompileCommandTestable }

function TCompileCommandTestable.ExposedBuildCommand(const ASourcePath: string): string;
begin
  Result := BuildCompilerCommand(ASourcePath);
end;

{ TTestCheckCommand }

function TCheckCommandTestable.ExposedBuildCommand(const ASourcePath: string): string;
begin
  Result := BuildCompilerCommand(ASourcePath);
end;

procedure TTestCheckCommand.SetUp;
begin
  TUtils.SetCompilerBackend(TBlaiseBackend.Create('blaise'));
  FConfig := TProjectConfig.Create();
  FConfig.Name := 'demo';
  FConfig.Version := '1.0.0';
  FConfig.BuildConfig.ExecutableName := 'demo';
  FProfileIds := TStringList.Create();
end;

procedure TTestCheckCommand.TearDown;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
end;

procedure TTestCheckCommand.TestChecksWithoutOutput;
var
  Cmd: string;
begin
  Cmd := TCheckCommandTestable.Create(FConfig, FProfileIds).ExposedBuildCommand('src/main/pascal/Main.pas');
  AssertTrue(Cmd, Pos('blaise --source src/main/pascal/Main.pas', Cmd) = 0);
  AssertTrue(Cmd, Pos(' --check', Cmd) >= 0);
  AssertEquals('no executable', -1, Pos('--output', Cmd));
  AssertEquals('no compiled units', -1, Pos('--unit-cache', Cmd));
  Cmd := TCompileCommandTestable.Create(FConfig, FProfileIds).ExposedBuildCommand('src/main/pascal/Main.pas');
  AssertEquals('compile compiles', -1, Pos('--check', Cmd));
end;

procedure TTestCheckCommand.TestNoIncrementalChangesNothing;
var
  Cmd: string;
begin
  TUtils.GetCompilerBackend().NoIncremental := True;
  Cmd := TCheckCommandTestable.Create(FConfig, FProfileIds).ExposedBuildCommand('src/main/pascal/Main.pas');
  AssertEquals(-1, Pos('--no-incremental', Cmd));
end;

procedure TTestCheckCommand.TestKeepsDefinesAndUnitPaths;
var
  Cmd: string;
begin
  FConfig.BuildConfig.Defines.Add('FEATURE');
  Cmd := TCheckCommandTestable.Create(FConfig, FProfileIds).ExposedBuildCommand('target/bootstrap_program.pas');
  AssertTrue(Cmd, Pos('--define FEATURE', Cmd) >= 0);
  AssertTrue(Cmd, Pos(NativePath('--unit-path src/main/pascal'), Cmd) >= 0);
end;

{ Resources are processed first, as sources include filtered ones. }
procedure TTestCheckCommand.TestNameAndDependencies;
var
  Cmd: TCheckCommandTestable;
begin
  Cmd := TCheckCommandTestable.Create(FConfig, FProfileIds);
  AssertEquals('check', Cmd.Name);
  AssertEquals(1, Cmd.GetDependencies().Count);
  AssertEquals('process-resources', Cmd.GetDependencies()[0].Name);
end;

{ FPC cannot analyse without generating code: an error, not a full build. }
procedure TTestCheckCommand.TestCompilerWithoutACheckModeIsAnError;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  AssertEquals('', TUtils.GetCompilerBackend().CheckFlag());
  AssertEquals(1, TCheckCommandTestable.Create(FConfig, FProfileIds).Execute());
end;

procedure TTestCheckCommand.TestWarningsAreFoundInTheOutput;
var
  L: TStringList;
begin
  L := TCheckCommand.WarningsIn('# Build command:' + #10 + 'blaise --check' + #10 +
    'warning: unreadable iface in x.o' + #10 +
    'Warning: a at line 1 col 2 in u' + #10 + 'Warning: b at line 3 col 4 in u' + #10 +
    'Warning: a at line 1 col 2 in u' + #10);
  AssertEquals(2, L.Count);
  AssertEquals('Warning: a at line 1 col 2 in u', L[0]);
  AssertEquals('Warning: b at line 3 col 4 in u', L[1]);
end;

{ TTestCompileCommandLibraryLinking }

procedure TTestCompileCommandLibraryLinking.SetUp;
begin
  FConfig := TProjectConfig.Create();
  FConfig.Name := 'test-lib';
  FConfig.Version := '1.0.0';
  FProfileIds := TStringList.Create();
end;

procedure TTestCompileCommandLibraryLinking.TearDown;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  FProfileIds.Free();
  FConfig.Free();
end;

function TTestCompileCommandLibraryLinking.BuildCommand: string;
var
  Cmd: TCompileCommandTestable;
begin
  Cmd := TCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    Result := Cmd.ExposedBuildCommand('target/bootstrap_program.pas');
  finally
    Cmd.Free();
  end;
end;

procedure TTestCompileCommandLibraryLinking.TestFPCLibrarySkipsLinking;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  FConfig.BuildConfig.ProjectType := ptLibrary;
  AssertTrue('Library build passes -Cn', Pos(' -Cn', BuildCommand()) >= 0);
end;

procedure TTestCompileCommandLibraryLinking.TestFPCApplicationIsLinked;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  FConfig.BuildConfig.ProjectType := ptApplication;
  AssertEquals('Application build must link', -1, Pos(' -Cn', BuildCommand()));
end;

procedure TTestCompileCommandLibraryLinking.TestBlaiseLibraryHasNoFPCSkipLinkFlag;
begin
  TUtils.SetCompilerBackend(TBlaiseBackend.Create('blaise'));
  FConfig.BuildConfig.ProjectType := ptLibrary;
  AssertEquals('FPC-only flag not passed to Blaise', -1, Pos(' -Cn', BuildCommand()));
end;

{ TTestCompileCommandUnitPaths }

procedure TTestCompileCommandUnitPaths.SetUp;
begin
  { The unit paths depend on the backend; FPC's, whatever ran before }
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  FConfig := TProjectConfig.Create();
  FConfig.Name := 'test-module';
  FConfig.Version := '1.0.0';
  FProfileIds := TStringList.Create();
end;

procedure TTestCompileCommandUnitPaths.TearDown;
begin
  FProfileIds.Free();
  FConfig.Free();
end;

procedure TTestCompileCommandUnitPaths.TestOutOfTreeUnitPathNotPrefixedWithSourceDir;
var
  Cmd: TCompileCommandTestable;
  CmdLine: string;
  OutOfTreePath: string;
begin
  OutOfTreePath := '../../framework/src/main/pascal/corelib';
  FConfig.BuildConfig.UnitPaths.Add(TConditionalPath.Create(OutOfTreePath));

  Cmd := TCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/main/pascal/main.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue(
    'Out-of-tree path must appear in -Fu without sourceDirectory prefix',
    Pos(NativePath('-Fu../../framework/src/main/pascal/corelib'), CmdLine) >= 0
  );
  AssertEquals(
    'Out-of-tree path must NOT be prefixed with sourceDirectory',
    -1, Pos(NativePath('-Fusrc/main/pascal/../../'), CmdLine)
  );
end;

procedure TTestCompileCommandUnitPaths.TestInTreeUnitPathPrefixedWithSourceDir;
var
  Cmd: TCompileCommandTestable;
  CmdLine: string;
begin
  FConfig.BuildConfig.UnitPaths.Add(TConditionalPath.Create('corelib'));

  Cmd := TCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/main/pascal/main.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue(
    'In-tree path must be resolved relative to sourceDirectory',
    Pos(NativePath('-Fusrc/main/pascal/corelib'), CmdLine) >= 0
  );
end;

{ TTestModuleSourcePaths }

const
  DepUnitsPath = '/dep/core/target/units';
  DepSourcePath = '/dep/core/src/main/pascal';

procedure TTestModuleSourcePaths.SetUp;
begin
  FConfig := TProjectConfig.Create();
  FConfig.Name := 'test-module';
  FConfig.Version := '1.0.0';
  FConfig.BuildConfig.ResolvedModulePaths.Add(DepUnitsPath);
  FConfig.BuildConfig.ResolvedModuleSourcePaths.Add(DepSourcePath);
  FProfileIds := TStringList.Create();
  TUtils.SetCompilerBackend(TBlaiseBackend.Create('blaise'));
end;

procedure TTestModuleSourcePaths.TearDown;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  FProfileIds.Free();
  FConfig.Free();
end;

procedure TTestModuleSourcePaths.TestBlaiseCompileIncludesDepSourcePaths;
var
  Cmd: TCompileCommandTestable;
  CmdLine: string;
begin
  Cmd := TCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/main/pascal/main.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue('Dependency source directory must be a unit path: ' + CmdLine,
    Pos(NativePath('--unit-path ' + DepSourcePath), CmdLine) >= 0);
  AssertTrue('Cached dependency units must be searched before its sources',
    Pos(NativePath('--unit-path ' + DepUnitsPath), CmdLine) <
    Pos(NativePath('--unit-path ' + DepSourcePath), CmdLine));
end;

procedure TTestModuleSourcePaths.TestBlaiseTestCompileIncludesDepSourcePaths;
var
  Cmd: TTestCompileCommandTestable;
  CmdLine: string;
begin
  Cmd := TTestCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/test/pascal/TestRunner.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue('Dependency source directory must be a unit path: ' + CmdLine,
    Pos(NativePath('--unit-path ' + DepSourcePath), CmdLine) >= 0);
end;

procedure TTestModuleSourcePaths.TestFPCOmitsDepSourcePaths;
var
  Cmd: TCompileCommandTestable;
  CmdLine: string;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  Cmd := TCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/main/pascal/main.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue('FPC still gets the dependency units', Pos(NativePath('-Fu' + DepUnitsPath), CmdLine) >= 0);
  AssertEquals('FPC must not get the dependency sources',
    -1, Pos(NativePath(DepSourcePath), CmdLine));
end;

{ TTestCompileCommandTestable }

function TTestCompileCommandTestable.ExposedBuildCommand(const ATestSourcePath: string): string;
begin
  Result := BuildTestCompilerCommand(ATestSourcePath);
end;

{ TTestCompileCommandModulePaths }

procedure TTestCompileCommandModulePaths.SetUp;
begin
  FConfig := TProjectConfig.Create();
  FConfig.Name := 'test-module';
  FConfig.Version := '1.0.0';
  FProfileIds := TStringList.Create();
end;

procedure TTestCompileCommandModulePaths.TearDown;
begin
  FProfileIds.Free();
  FConfig.Free();
end;

procedure TTestCompileCommandModulePaths.TestModuleDepPathsIncludedInTestCompileCommand;
var
  Cmd: TTestCompileCommandTestable;
  CmdLine: string;
  ModPath: string;
begin
  ModPath := '/some/dep/target/units';
  FConfig.BuildConfig.ResolvedModulePaths.Add(ModPath);

  Cmd := TTestCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/test/pascal/TestRunner.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue(
    'test compile command must include -Fu for ResolvedModulePaths: ' + ModPath,
    Pos(NativePath('-Fu' + ModPath), CmdLine) >= 0
  );
end;

procedure TTestCompileCommandModulePaths.TestMultipleModuleDepPathsAllIncluded;
var
  Cmd: TTestCompileCommandTestable;
  CmdLine: string;
  Path1, Path2: string;
begin
  Path1 := '/dep/one/target/units';
  Path2 := '/dep/two/target/units';
  FConfig.BuildConfig.ResolvedModulePaths.Add(Path1);
  FConfig.BuildConfig.ResolvedModulePaths.Add(Path2);

  Cmd := TTestCompileCommandTestable.Create(FConfig, FProfileIds);
  try
    CmdLine := Cmd.ExposedBuildCommand('src/test/pascal/TestRunner.pas');
  finally
    Cmd.Free();
  end;

  AssertTrue(
    'test compile command must include -Fu for first module path: ' + Path1,
    Pos(NativePath('-Fu' + Path1), CmdLine) >= 0
  );
  AssertTrue(
    'test compile command must include -Fu for second module path: ' + Path2,
    Pos(NativePath('-Fu' + Path2), CmdLine) >= 0
  );
end;

initialization
  RegisterTest(TTestCheckCommand);
  RegisterTest(TTestCompileCommandUnitPaths);
  RegisterTest(TTestCompileCommandLibraryLinking);
  RegisterTest(TTestCompileCommandModulePaths);
  RegisterTest(TTestModuleSourcePaths);
  RegisterTest(TTestCommandNoTestDir);

end.
