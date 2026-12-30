{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.Package;

interface

uses
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Command,
  PasBuild.Command.Clean,
  PasBuild.Command.Compile,
  PasBuild.Utils;

type
  { Package command - creates release archive }
  TPackageCommand = class(TBuildCommand)
  private
    function GetArchiveFileName: string;
    function FindFileWithVariants(const ABaseName: string): string;
    function CreateArchive(const AArchiveName: string): Int;
  protected
    function GetName: string; override;
  public
    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;
  end;

implementation

{ TPackageCommand }

function TPackageCommand.GetName: string;
begin
  Result := 'package';
end;

function TPackageCommand.GetDependencies: TBuildCommandList;
begin
  Result := TBuildCommandList.Create(); // Don't own the objects
  try
    // Package depends on: clean → compile
    Result.Add(TCleanCommand.Create(Config, ProfileIds));
    Result.Add(TCompileCommand.Create(Config, ProfileIds));
  except
    Result.Free();
    raise;
  end;
end;

function TPackageCommand.GetArchiveFileName: string;
var
  BaseName, OutputDir: string;
begin
  // Archive name: target/<executableName>-<version>-<cpu>-<os>.zip
  // The platform suffix (cpu-os) allows co-existing release archives for
  // different platforms (linux, windows, darwin) without name collisions.
  // The FPC version is intentionally omitted — end users only care about
  // CPU and OS, not which compiler version produced the binary.
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);

  BaseName := Config.BuildConfig.ExecutableName;
  if BaseName = '' then
    BaseName := 'app';

  Result := OutputDir + DirectorySeparator +
            BaseName + '-' + Config.Version + '-' +
            TUtils.GetPackagePlatformSuffix() + '.zip';
end;

function TPackageCommand.FindFileWithVariants(const ABaseName: string): string;
const
  // Common documentation file extensions (plus no extension)
  FileExtensions: array[0..4] of string = (
    '',           // No extension (e.g., README, LICENSE)
    '.txt',
    '.md',
    '.adoc',
    '.rst'
  );
var
  Extension, FileName: string;
begin
  Result := '';

  // Try each extension variant
  for Extension in FileExtensions do
  begin
    FileName := ABaseName + Extension;
    if FileExists(FileName) then
    begin
      Result := FileName;
      Exit;
    end;
  end;
end;

function TPackageCommand.CreateArchive(const AArchiveName: string): Int;
var
  Zip: TZipBuilder;
  OutputDir, ExeName, ExePath: string;
  LicenseFile, ReadmeFile, ManifestFile: string;
  FilesToAdd: TStringList;
  FileToAdd: string;
begin
  Result := 0;

  // Get executable path
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);
  ExeName := Config.BuildConfig.ExecutableName;
  if ExeName = '' then
    ExeName := 'app';
  ExeName := ExeName + TUtils.GetPlatformExecutableSuffix();
  ExePath := OutputDir + DirectorySeparator + ExeName;

  // Check if executable exists
  if not FileExists(ExePath) then
  begin
    if Config.BuildConfig.ProjectType = ptLibrary then
      TUtils.LogError('A library has no executable to package; use install or publish')
    else
      TUtils.LogError('Executable not found: ' + ExePath);
    Result := 1;
    Exit;
  end;

  // Build list of files to include
  FilesToAdd := TStringList.Create();
  try
    // Always include the executable
    FilesToAdd.Add(ExePath);

    // Include LICENSE if it exists (try LICENSE and COPYING)
    LicenseFile := FindFileWithVariants('LICENSE');
    if LicenseFile = '' then
      LicenseFile := FindFileWithVariants('COPYING');

    if LicenseFile <> '' then
      FilesToAdd.Add(LicenseFile)
    else
      TUtils.LogInfo('LICENSE/COPYING file not found, skipping');

    // Include README if it exists
    ReadmeFile := FindFileWithVariants('README');
    if ReadmeFile <> '' then
      FilesToAdd.Add(ReadmeFile)
    else
      TUtils.LogInfo('README file not found, skipping');

    // Include manifest file if it exists (Windows DPI-aware configuration)
    // Manifest files are only used on Windows platforms
    if ExtractFileExt(ExeName) = '.exe' then
    begin
      ManifestFile := ExePath + '.manifest';
      if FileExists(ManifestFile) then
        FilesToAdd.Add(ManifestFile)
      else
        TUtils.LogInfo('Manifest file not found, skipping');
    end;

    // Create the ZIP archive
    Zip := TZipBuilder.Create();
    try

      // Add files with flat structure (no directories)
      for FileToAdd in FilesToAdd do
      begin
        TUtils.LogInfo('Adding to archive: ' + FileToAdd);
        Zip.Add(FileToAdd, ExtractFileName(FileToAdd));
      end;

      // Create the archive
      Zip.WriteTo(AArchiveName);

      TUtils.LogInfo('Created archive: ' + AArchiveName);

    finally
      Zip.Free();
    end;

  finally
    FilesToAdd.Free();
  end;
end;

function TPackageCommand.Execute: Int;
var
  ArchiveName: string;
begin
  Result := 0;

  TUtils.LogInfo('Creating release package...');

  // Get archive filename
  ArchiveName := GetArchiveFileName();

  // Delete existing archive if present
  if FileExists(ArchiveName) then
  begin
    TUtils.LogInfo('Removing existing archive: ' + ArchiveName);
    if not TUtils.TryDeleteFile(ArchiveName) then
    begin
      TUtils.LogError('Failed to delete existing archive: ' + ArchiveName);
      Result := 1;
      Exit;
    end;
  end;

  // Create the archive
  Result := CreateArchive(ArchiveName);

  if Result = 0 then
    TUtils.LogInfo('Package created successfully: ' + ArchiveName)
  else
    TUtils.LogError('Package creation failed');
end;

end.
