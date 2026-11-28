{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Remote.Builder;

interface

uses
  StrUtils,
  Classes, SysUtils,
  PasBuild.Dependencies,
  PasBuild.Remote.Manifest;

type
  EBuildPipelineError = class(EDependencyError);

  TRemoteBuilder = class
  private
    FVerbose: Boolean;
    FConnectTimeout: Int;
    FReadTimeout: Int;
  public
    constructor Create(AConnectTimeout: Int = 30;
      AReadTimeout: Int = 60);

    procedure BuildAndInstall(AManifest: TReleaseManifest);

    static function DetectProjectRoot(const AExtractDir: string): string;
    static procedure ExtractArchive(const AZipPath, ADestDir: string);
    static function GetDownloadCachePath(const AName, AVersion: string): string;
    static function GetBuildExtractPath(const AName, AVersion: string): string;

    property Verbose: Boolean read FVerbose write FVerbose;
  end;

implementation

uses
  Generics.Collections, IO.Files, Compression.Zip,
  PasBuild.Utils,
  PasBuild.Remote,
  PasBuild.Crypto.SHA256;

function DeleteDirectoryRecursive(const ADirName: string): Boolean;
begin
  Result := True;
  try
    if GetFileKind(ADirName, False) <> fkNone then
      DeleteTree(ADirName);
  except
    Result := False;
  end;
end;

{ TRemoteBuilder }

constructor TRemoteBuilder.Create(AConnectTimeout: Int;
  AReadTimeout: Int);
begin
  inherited Create();
  FVerbose := False;
  FConnectTimeout := AConnectTimeout;
  FReadTimeout := AReadTimeout;
end;

static function TRemoteBuilder.GetDownloadCachePath(
  const AName, AVersion: string): string;
begin
  Result := TUtils.GetDownloadCacheDir() + DirectorySeparator +
    AName + '-' + AVersion + '-src.zip';
end;

static function TRemoteBuilder.GetBuildExtractPath(
  const AName, AVersion: string): string;
begin
  Result := TUtils.GetBuildCacheDir() + DirectorySeparator +
    AName + '-' + AVersion;
end;

{ True when an archive entry name could write outside the extraction
  directory: absolute paths, drive letters, or '..' path segments.
  FPC 3.2.2's TUnZipper performs no such checks itself (zip-slip). }
function IsUnsafeArchiveEntryName(const AEntryName: string): Boolean;
var
  Normalized: string;
begin
  Result := True;

  Normalized := ReplaceAll(AEntryName, '\', '/');
  if Normalized = '' then
    Exit;
  if Normalized[0] = Ord('/') then
    Exit;
  if (Length(Normalized) >= 2) and (Normalized[1] = Ord(':')) then
    Exit;
  if (Normalized = '..') or
     StartsStr('../', Normalized) or
     (Pos('/../', Normalized) >= 0) or
     EndsStr('/..', Normalized) then
    Exit;

  Result := False;
end;

{ FPC 3.2.2's TUnZipper applies Unix permissions only for entries whose
  creator OS is Unix; entries written on macOS ("osx") extract as mode 000,
  leaving every source file unreadable. Source archives never need special
  bits (remote builds execute nothing from the archive), so normalise the
  whole tree to 0644 files / 0755 directories. }
procedure NormaliseExtractedPermissions(const ADir: string);
{$IFDEF UNIX}
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  Path: string;
begin
  SetPermissions(ADir, &755);
  try
    Entries := ListDirectory(ADir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    Path := IncludeTrailingPathDelimiter(ADir) + E.Name;
    if E.Kind = fkSymlink then
      Continue;
    if E.Kind = fkDirectory then
      NormaliseExtractedPermissions(Path)
    else
      SetPermissions(Path, &644);
  end;
end;
{$ELSE}
begin
  // Windows has no Unix mode bits; nothing to normalise
end;
{$ENDIF}

static procedure TRemoteBuilder.ExtractArchive(const AZipPath, ADestDir: string);
var
  Unzip: TZipReader;
  I: Int;
  EntryName: string;
begin
  Unzip := TZipReader.Create(AZipPath);
  for I := 0 to Unzip.Count - 1 do
  begin
    EntryName := Unzip.Entries[I].Name;
    if IsUnsafeArchiveEntryName(EntryName) then
      raise EBuildPipelineError.CreateFmt(
        'Archive "%s" contains an entry with an unsafe path: "%s". ' +
        'Extraction aborted to prevent writing outside the target directory.',
        [AZipPath, EntryName]);
  end;
  ForceDirectories(ADestDir);
  Unzip.ExtractAll(ADestDir);
  Unzip.Close();
  NormaliseExtractedPermissions(ADestDir);
end;

static function TRemoteBuilder.DetectProjectRoot(
  const AExtractDir: string): string;
var
  SubDirs: TStringList;
  ProjectXmlPath: string;
begin
  ProjectXmlPath := IncludeTrailingPathDelimiter(AExtractDir) + 'project.xml';
  if FileExists(ProjectXmlPath) then
    Exit(ExcludeTrailingPathDelimiter(AExtractDir));

  SubDirs := TUtils.ListNames(AExtractDir, True);
  if SubDirs.Count = 1 then
  begin
    ProjectXmlPath := IncludeTrailingPathDelimiter(AExtractDir) +
      SubDirs[0] + DirectorySeparator + 'project.xml';
    if FileExists(ProjectXmlPath) then
      Exit(IncludeTrailingPathDelimiter(AExtractDir) + SubDirs[0]);
  end;

  raise EBuildPipelineError.CreateFmt(
    'Cannot find project.xml in extracted archive at "%s". ' +
    'The archive must contain project.xml at the root or inside a single ' +
    'top-level directory.', [AExtractDir]);
end;

procedure TRemoteBuilder.BuildAndInstall(AManifest: TReleaseManifest);
var
  DownloadPath, ExtractDir, ProjectRoot: string;
  Client: TRemoteClient;
  PasBuildExe, CompilerExe, Output: string;
  SubArgs: array of string;
  SubEnv: TStringList;
  ExitCode: Int;

  procedure BuildSubprocessArgs(const AGoal: string);
  begin
    if CompilerExe <> '' then
    begin
      SetLength(SubArgs, 3);
      SubArgs[0] := AGoal;
      SubArgs[1] := '--compiler';
      SubArgs[2] := CompilerExe;
    end
    else
    begin
      SetLength(SubArgs, 1);
      SubArgs[0] := AGoal;
    end;
  end;

begin
  // Defence in depth: the manifest parser validates these already, but the
  // values are about to become filesystem paths and a recursive delete target
  if not TUtils.IsValidPackageName(AManifest.Name) then
    raise EBuildPipelineError.CreateFmt(
      'Refusing to build package with invalid name: "%s"', [AManifest.Name]);
  if not TUtils.IsValidPackageVersion(AManifest.Version) then
    raise EBuildPipelineError.CreateFmt(
      'Refusing to build package "%s" with invalid version: "%s"',
      [AManifest.Name, AManifest.Version]);
  if AManifest.OriginSHA256 = '' then
    raise EBuildPipelineError.CreateFmt(
      'Refusing to build package "%s:%s": the manifest provides no ' +
      '<sha256> checksum, so the download cannot be verified',
      [AManifest.Name, AManifest.Version]);

  DownloadPath := GetDownloadCachePath(AManifest.Name, AManifest.Version);
  ExtractDir := GetBuildExtractPath(AManifest.Name, AManifest.Version);

  ForceDirectories(ExtractFileDir(DownloadPath));

  if not FileExists(DownloadPath) then
  begin
    TUtils.LogInfo('  Downloading ' + AManifest.Name + ':' +
      AManifest.Version + '...');

    Client := TRemoteClient.Create(FConnectTimeout, FReadTimeout);
    try
      Client.DownloadFile(AManifest.OriginUrl, DownloadPath,
        AManifest.OriginSHA256);
    finally
      Client.Free();
    end;

    TUtils.LogInfo('  Download complete, checksum verified');
  end
  else
  begin
    TUtils.LogInfo('  Using cached archive: ' + DownloadPath);
    if AManifest.OriginSHA256 <> '' then
    begin
      if LowerCase(SHA256File(DownloadPath)) <>
         LowerCase(AManifest.OriginSHA256) then
      begin
        DeleteFile(DownloadPath);
        raise EBuildPipelineError.CreateFmt(
          'Cached archive for "%s:%s" failed checksum verification. ' +
          'The cached file has been removed. Retry to re-download.',
          [AManifest.Name, AManifest.Version]);
      end;
    end;
  end;

  if DirectoryExists(ExtractDir) then
    DeleteDirectoryRecursive(ExtractDir);
  ForceDirectories(ExtractDir);

  TUtils.LogInfo('  Extracting archive...');
  ExtractArchive(DownloadPath, ExtractDir);

  ProjectRoot := DetectProjectRoot(ExtractDir);
  TUtils.LogInfo('  Project root: ' + ProjectRoot);

  PasBuildExe := TUtils.GetSelfExePath();

  // Forward the resolved compiler so the subprocess installs under the
  // same target quadruplet this process will look the artifact up with
  CompilerExe := '';
  if Assigned(TUtils.GetCompilerBackend()) then
    CompilerExe := TUtils.GetCompilerBackend().Executable;

  // Extend the cross-process resolve stack so the subprocess can detect
  // dependency cycles that span package boundaries (A needs B needs A
  // would otherwise fork subprocesses without bound)
  SubEnv := TStringList.Create();
  try
    SubEnv.Add('PASBUILD_RESOLVE_STACK=' + TUtils.AppendToResolveStack(
      GetEnvironmentVariable('PASBUILD_RESOLVE_STACK'),
      AManifest.Name + ':' + AManifest.Version));

    TUtils.LogInfo('  Compiling ' + AManifest.Name + ':' +
      AManifest.Version + '...');
    BuildSubprocessArgs('compile');
    ExitCode := TUtils.ExecuteProcessInDirWithCapture(
      PasBuildExe, SubArgs, ProjectRoot, Output, SubEnv);
    if ExitCode <> 0 then
    begin
      TUtils.LogError('  Compile output:');
      TUtils.LogError(Output);
      raise EBuildPipelineError.CreateFmt(
        'Failed to compile remote dependency "%s:%s" (exit code %d)',
        [AManifest.Name, AManifest.Version, ExitCode]);
    end;

    if FVerbose then
      TUtils.LogInfo('  Compile output: ' + Output);

    TUtils.LogInfo('  Installing ' + AManifest.Name + ':' +
      AManifest.Version + '...');
    BuildSubprocessArgs('install');
    ExitCode := TUtils.ExecuteProcessInDirWithCapture(
      PasBuildExe, SubArgs, ProjectRoot, Output, SubEnv);
    if ExitCode <> 0 then
    begin
      TUtils.LogError('  Install output:');
      TUtils.LogError(Output);
      raise EBuildPipelineError.CreateFmt(
        'Failed to install remote dependency "%s:%s" (exit code %d)',
        [AManifest.Name, AManifest.Version, ExitCode]);
    end;

    if FVerbose then
      TUtils.LogInfo('  Install output: ' + Output);
  finally
    SubEnv.Free();
  end;

  TUtils.LogInfo('  Cleaning up build directory...');
  DeleteDirectoryRecursive(ExtractDir);

  TUtils.LogInfo('  Installed ' + AManifest.Name + ':' +
    AManifest.Version + ' successfully');
end;

end.
