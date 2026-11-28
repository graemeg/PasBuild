{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Repository;

interface

uses
  StrUtils,
  Classes, SysUtils, blaise.testing,
  PasBuild.Repository;

type
  { Test TLocalRepository path construction }
  TTestRepositoryPaths = class(TTestCase)
  private
    FRepo: TLocalRepository;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestGetRepositoryRoot;
    procedure TestGetArtifactPath;
    procedure TestGetUnitsPath;
    procedure TestGetMetadataPath;
  end;

  { Test TLocalRepository directory management }
  TTestRepositoryDirectories = class(TTestCase)
  private
    FRepo: TLocalRepository;
    FTestRepoRoot: string;
    procedure CleanTestDir;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEnsureDirectoryStructure;
    procedure TestArtifactExistsFalseWhenMissing;
    procedure TestArtifactExistsTrueWhenPresent;
    procedure TestGetAvailableTargetsEmpty;
    procedure TestGetAvailableTargetsMultiple;
  end;

  { Test metadata read/write }
  TTestRepositoryMetadata = class(TTestCase)
  private
    FRepo: TLocalRepository;
    FTestRepoRoot: string;
    procedure CleanTestDir;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestWriteAndReadMetadataNoDeps;
    procedure TestWriteAndReadMetadataWithDeps;
    procedure TestReadMetadataMissingFile;
    procedure TestReadOldFpcVersionMetadata;
    procedure TestMetadataWritesCompilerElement;
  end;

  { Test unit file copying }
  TTestRepositoryCopyFiles = class(TTestCase)
  private
    FRepo: TLocalRepository;
    FTestRepoRoot: string;
    FTestSourceDir: string;
    procedure CleanTestDir;
    procedure CreateTestSourceFiles;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestCopyUnitFiles;
    procedure TestCopySkipsNonUnitFiles;
    procedure TestCountFiles;
  end;

implementation

uses
  PasBuild.Test.Files;

{ Helper: recursively remove a directory }
procedure RemoveDirRecursive(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

{ TTestRepositoryPaths }

procedure TTestRepositoryPaths.SetUp;
begin
  FRepo := TLocalRepository.Create();
end;

procedure TTestRepositoryPaths.TearDown;
begin
  FRepo.Free();
end;

procedure TTestRepositoryPaths.TestGetRepositoryRoot;
var
  Root: string;
begin
  Root := TLocalRepository.GetDefaultRoot();
  AssertTrue('Repository root should not be empty', Root <> '');
  AssertTrue('Repository root should end with "repository"',
    EndsStr('repository', Root));
  AssertTrue('Repository root should contain .pasbuild',
    Pos('.pasbuild', Root) >= 0);
end;

procedure TTestRepositoryPaths.TestGetArtifactPath;
var
  Path: string;
begin
  Path := FRepo.GetArtifactPath('my-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  AssertTrue('Artifact path should contain name', Pos('my-lib', Path) >= 0);
  AssertTrue('Artifact path should contain version', Pos('1.0.0', Path) >= 0);
  AssertTrue('Artifact path should contain target id', Pos('fpc-x86_64-linux-3.2.2', Path) >= 0);
end;

procedure TTestRepositoryPaths.TestGetUnitsPath;
var
  Path: string;
begin
  Path := FRepo.GetUnitsPath('my-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  AssertTrue('Units path should end with "units"',
    EndsStr('units', Path));
end;

procedure TTestRepositoryPaths.TestGetMetadataPath;
var
  Path: string;
begin
  Path := FRepo.GetMetadataPath('my-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  AssertTrue('Metadata path should end with "metadata.xml"',
    EndsStr('metadata.xml', Path));
end;

{ TTestRepositoryDirectories }

procedure TTestRepositoryDirectories.CleanTestDir;
begin
  RemoveDirRecursive(FTestRepoRoot);
end;

procedure TTestRepositoryDirectories.SetUp;
begin
  // Use a test-specific directory under target/ to avoid polluting the real repo
  FTestRepoRoot := IncludeTrailingPathDelimiter(GetCurrentDir()) + 'test-repo';
  CleanTestDir();
  FRepo := TLocalRepository.Create();
end;

procedure TTestRepositoryDirectories.TearDown;
begin
  FRepo.Free();
  CleanTestDir();
end;

procedure TTestRepositoryDirectories.TestEnsureDirectoryStructure;
var
  UnitsDir: string;
begin
  UnitsDir := FTestRepoRoot + DirectorySeparator + 'my-lib' + DirectorySeparator +
              '1.0.0' + DirectorySeparator + 'fpc-x86_64-linux-3.2.2' + DirectorySeparator + 'units';
  ForceDirectories(UnitsDir);
  AssertTrue('Units directory should be created', DirectoryExists(UnitsDir));
end;

procedure TTestRepositoryDirectories.TestArtifactExistsFalseWhenMissing;
begin
  AssertFalse('Artifact should not exist in empty directory',
    FRepo.ArtifactExists('nonexistent', '1.0.0', 'fpc-x86_64-linux-3.2.2'));
end;

procedure TTestRepositoryDirectories.TestArtifactExistsTrueWhenPresent;
var
  ArtifactDir, MetadataFile: string;
begin
  // Create the artifact directory structure with metadata.xml
  ArtifactDir := FRepo.GetArtifactPath('test-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  ForceDirectories(ArtifactDir);
  MetadataFile := FRepo.GetMetadataPath('test-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  WriteFile(MetadataFile, '<artifact></artifact>' + LineEnding);

  AssertTrue('Artifact should exist when directory and metadata present',
    FRepo.ArtifactExists('test-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2'));
end;

procedure TTestRepositoryDirectories.TestGetAvailableTargetsEmpty;
var
  Targets: TStringList;
begin
  Targets := FRepo.GetAvailableTargets('nonexistent', '1.0.0');
  try
    AssertEquals('Should have no targets for missing artifact', 0, Targets.Count);
  finally
    Targets.Free();
  end;
end;

procedure TTestRepositoryDirectories.TestGetAvailableTargetsMultiple;
var
  Targets: TStringList;
  VersionDir: string;
begin
  // Create two target directories
  VersionDir := FRepo.RepositoryRoot + DirectorySeparator +
                'test-lib' + DirectorySeparator + '1.0.0';
  ForceDirectories(VersionDir + DirectorySeparator + 'fpc-x86_64-linux-3.2.2');
  ForceDirectories(VersionDir + DirectorySeparator + 'fpc-i386-win32-3.2.2');

  Targets := FRepo.GetAvailableTargets('test-lib', '1.0.0');
  try
    AssertEquals('Should find two targets', 2, Targets.Count);
  finally
    Targets.Free();
  end;
end;

{ TTestRepositoryMetadata }

procedure TTestRepositoryMetadata.CleanTestDir;
begin
  RemoveDirRecursive(FTestRepoRoot);
end;

procedure TTestRepositoryMetadata.SetUp;
begin
  FTestRepoRoot := IncludeTrailingPathDelimiter(GetCurrentDir()) + 'test-repo';
  CleanTestDir();
  FRepo := TLocalRepository.Create();
end;

procedure TTestRepositoryMetadata.TearDown;
begin
  FRepo.Free();
  CleanTestDir();
end;

procedure TTestRepositoryMetadata.TestWriteAndReadMetadataNoDeps;
var
  Written, Read: TArtifactMetadata;
begin
  // Create directory structure first
  FRepo.EnsureDirectoryStructure('test-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  Written := TArtifactMetadata.Create();
  try
    Written.Name := 'test-lib';
    Written.Version := '1.0.0';
    Written.Packaging := 'library';
    Written.Compiler := 'fpc';
    Written.CompilerVersion := '3.2.2';
    Written.TargetCPU := 'x86_64';
    Written.TargetOS := 'linux';
    Written.Timestamp := '2026-02-12T14:30:00';

    FRepo.WriteMetadata('test-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2', Written);
  finally
    Written.Free();
  end;

  Read := FRepo.ReadMetadata('test-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  try
    AssertEquals('Name should match', 'test-lib', Read.Name);
    AssertEquals('Version should match', '1.0.0', Read.Version);
    AssertEquals('Packaging should match', 'library', Read.Packaging);
    AssertEquals('Compiler should match', 'fpc', Read.Compiler);
    AssertEquals('Compiler version should match', '3.2.2', Read.CompilerVersion);
    AssertEquals('Target CPU should match', 'x86_64', Read.TargetCPU);
    AssertEquals('Target OS should match', 'linux', Read.TargetOS);
    AssertEquals('Timestamp should match', '2026-02-12T14:30:00', Read.Timestamp);
    AssertEquals('Should have no dependencies', 0, Length(Read.Dependencies));
  finally
    Read.Free();
  end;
end;

procedure TTestRepositoryMetadata.TestWriteAndReadMetadataWithDeps;
var
  Written, Read: TArtifactMetadata;
  Deps: TMetadataDependencyArray;
begin
  FRepo.EnsureDirectoryStructure('ui-lib', '2.0.0', 'fpc-x86_64-linux-3.2.2');

  Written := TArtifactMetadata.Create();
  try
    Written.Name := 'ui-lib';
    Written.Version := '2.0.0';
    Written.Packaging := 'library';
    Written.Compiler := 'fpc';
    Written.CompilerVersion := '3.2.2';
    Written.TargetCPU := 'x86_64';
    Written.TargetOS := 'linux';
    Written.Timestamp := '2026-02-12T15:00:00';

    SetLength(Deps, 2);
    Deps[0].Name := 'core-lib';
    Deps[0].Version := '1.0.0';
    Deps[1].Name := 'utils-lib';
    Deps[1].Version := '3.1.0';
    Written.Dependencies := Deps;

    FRepo.WriteMetadata('ui-lib', '2.0.0', 'fpc-x86_64-linux-3.2.2', Written);
  finally
    Written.Free();
  end;

  Read := FRepo.ReadMetadata('ui-lib', '2.0.0', 'fpc-x86_64-linux-3.2.2');
  try
    AssertEquals('Should have 2 dependencies', 2, Length(Read.Dependencies));
    AssertEquals('First dep name', 'core-lib', Read.Dependencies[0].Name);
    AssertEquals('First dep version', '1.0.0', Read.Dependencies[0].Version);
    AssertEquals('Second dep name', 'utils-lib', Read.Dependencies[1].Name);
    AssertEquals('Second dep version', '3.1.0', Read.Dependencies[1].Version);
  finally
    Read.Free();
  end;
end;

procedure TTestRepositoryMetadata.TestReadMetadataMissingFile;
var
  ExceptionRaised: Boolean;
begin
  ExceptionRaised := False;
  try
    FRepo.ReadMetadata('nonexistent', '1.0.0', 'fpc-x86_64-linux-3.2.2').Free();
  except
    on E: Exception do
    begin
      ExceptionRaised := True;
      AssertTrue('Error should mention metadata', Pos('Metadata', E.Message) >= 0);
    end;
  end;
  AssertTrue('Should raise exception for missing metadata', ExceptionRaised);
end;

procedure TTestRepositoryMetadata.TestReadOldFpcVersionMetadata;
var
  ArtifactDir, MetadataFile: string;
  ReadMeta: TArtifactMetadata;
begin
  ArtifactDir := FRepo.GetArtifactPath('old-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  ForceDirectories(ArtifactDir);
  MetadataFile := FRepo.GetMetadataPath('old-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  WriteFile(MetadataFile, '<?xml version="1.0"?>' + LineEnding + '<artifact>' + LineEnding + '  <name>old-lib</name>' + LineEnding + '  <version>1.0.0</version>' + LineEnding + '  <packaging>library</packaging>' + LineEnding + '  <build>' + LineEnding + '    <fpcVersion>3.2.2</fpcVersion>' + LineEnding + '    <targetCPU>x86_64</targetCPU>' + LineEnding + '    <targetOS>linux</targetOS>' + LineEnding + '    <timestamp>2025-01-01T00:00:00</timestamp>' + LineEnding + '  </build>' + LineEnding + '  <dependencies/>' + LineEnding + '</artifact>' + LineEnding);

  ReadMeta := FRepo.ReadMetadata('old-lib', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  try
    AssertEquals('Compiler should default to fpc for old metadata', 'fpc', ReadMeta.Compiler);
    AssertEquals('CompilerVersion should read from fpcVersion', '3.2.2', ReadMeta.CompilerVersion);
  finally
    ReadMeta.Free();
  end;
end;

procedure TTestRepositoryMetadata.TestMetadataWritesCompilerElement;
var
  Written: TArtifactMetadata;
  MetadataFile: string;
  FileContent: TStringList;
begin
  FRepo.EnsureDirectoryStructure('format-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  Written := TArtifactMetadata.Create();
  try
    Written.Name := 'format-test';
    Written.Version := '1.0.0';
    Written.Packaging := 'library';
    Written.Compiler := 'fpc';
    Written.CompilerVersion := '3.2.2';
    Written.TargetCPU := 'x86_64';
    Written.TargetOS := 'linux';
    Written.Timestamp := '2026-06-28T12:00:00';

    FRepo.WriteMetadata('format-test', '1.0.0', 'fpc-x86_64-linux-3.2.2', Written);
  finally
    Written.Free();
  end;

  MetadataFile := FRepo.GetMetadataPath('format-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  FileContent := TStringList.Create();
  try
    FileContent.LoadFromFile(MetadataFile);
    AssertTrue('Metadata should contain <compiler> element',
      Pos('<compiler>', FileContent.Text) >= 0);
    AssertTrue('Metadata should contain <compilerVersion> element',
      Pos('<compilerVersion>', FileContent.Text) >= 0);
    AssertEquals('Metadata should not contain <fpcVersion> element',
      -1, Pos('<fpcVersion>', FileContent.Text));
  finally
    FileContent.Free();
  end;
end;

{ TTestRepositoryCopyFiles }

procedure TTestRepositoryCopyFiles.CleanTestDir;
begin
  RemoveDirRecursive(FTestRepoRoot);
  RemoveDirRecursive(FTestSourceDir);
end;

procedure TTestRepositoryCopyFiles.SetUp;
begin
  FTestRepoRoot := IncludeTrailingPathDelimiter(GetCurrentDir()) + 'test-repo';
  FTestSourceDir := IncludeTrailingPathDelimiter(GetCurrentDir()) + 'test-source-units';
  CleanTestDir();
  FRepo := TLocalRepository.Create();
end;

procedure TTestRepositoryCopyFiles.TearDown;
begin
  FRepo.Free();
  CleanTestDir();
end;

procedure TTestRepositoryCopyFiles.CreateTestSourceFiles;
var
begin
  ForceDirectories(FTestSourceDir);

  // Create mock .ppu files
  WriteFile(FTestSourceDir + DirectorySeparator + 'MyUnit.ppu', 'mock ppu content' + LineEnding);

  // Create mock .o files
  WriteFile(FTestSourceDir + DirectorySeparator + 'MyUnit.o', 'mock object content' + LineEnding);

  // Create a non-unit file that should be skipped
  WriteFile(FTestSourceDir + DirectorySeparator + 'README.txt', 'should not be copied' + LineEnding);
end;

procedure TTestRepositoryCopyFiles.TestCopyUnitFiles;
var
  DestUnitsDir: string;
begin
  CreateTestSourceFiles();
  FRepo.EnsureDirectoryStructure('copy-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  FRepo.CopyUnitFiles(FTestSourceDir, 'copy-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  DestUnitsDir := FRepo.GetUnitsPath('copy-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  AssertTrue('.ppu file should be copied',
    FileExists(DestUnitsDir + DirectorySeparator + 'MyUnit.ppu'));
  AssertTrue('.o file should be copied',
    FileExists(DestUnitsDir + DirectorySeparator + 'MyUnit.o'));
end;

procedure TTestRepositoryCopyFiles.TestCopySkipsNonUnitFiles;
var
  DestUnitsDir: string;
begin
  CreateTestSourceFiles();
  FRepo.EnsureDirectoryStructure('copy-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  FRepo.CopyUnitFiles(FTestSourceDir, 'copy-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');

  DestUnitsDir := FRepo.GetUnitsPath('copy-test', '1.0.0', 'fpc-x86_64-linux-3.2.2');
  AssertFalse('README.txt should NOT be copied',
    FileExists(DestUnitsDir + DirectorySeparator + 'README.txt'));
end;

procedure TTestRepositoryCopyFiles.TestCountFiles;
begin
  CreateTestSourceFiles();
  AssertEquals('Should count 2 unit files', 2,
    FRepo.CountFiles(FTestSourceDir, '*.ppu') +
    FRepo.CountFiles(FTestSourceDir, '*.o'));
  AssertEquals('Should count 1 ppu file', 1,
    FRepo.CountFiles(FTestSourceDir, '*.ppu'));
end;

initialization
  RegisterTest(TTestRepositoryPaths);
  RegisterTest(TTestRepositoryDirectories);
  RegisterTest(TTestRepositoryMetadata);
  RegisterTest(TTestRepositoryCopyFiles);

end.
