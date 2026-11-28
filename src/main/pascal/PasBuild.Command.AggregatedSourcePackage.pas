{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.AggregatedSourcePackage;

interface

uses
  Classes, SysUtils, Generics.Collections, IO.Files,
  PasBuild.Types,
  PasBuild.Command,
  PasBuild.Utils;

type
  { Aggregated source package command - creates source archive for multi-module projects }
  TAggregatedSourcePackageCommand = class(TBuildCommand)
  private
    FRegistry: TModuleRegistry;
    FSelectedModule: string;
    function GetArchiveFileName: string;
    function FindFileWithVariants(const ABaseName: string): string;
    procedure AddDirectoryToZip(AZip: TZipBuilder; const ASourceDir, AArchivePrefix: string);
    procedure AddModuleToArchive(AZip: TZipBuilder; AModule: TModuleInfo; const AArchivePrefix: string);
    function CreateAggregatedSourceArchive(const AArchiveName: string): Int;
  protected
    function GetName: string; override;
  public
    constructor Create(AConfig: TProjectConfig; AProfileIds: TStringList;
      ARegistry: TModuleRegistry; const ASelectedModule: string = ''); reintroduce;
    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;
  end;

implementation

{ TAggregatedSourcePackageCommand }

constructor TAggregatedSourcePackageCommand.Create(AConfig: TProjectConfig; AProfileIds: TStringList;
  ARegistry: TModuleRegistry; const ASelectedModule: string = '');
begin
  inherited Create(AConfig, AProfileIds);
  FRegistry := ARegistry;
  FSelectedModule := ASelectedModule;
end;

function TAggregatedSourcePackageCommand.GetName: string;
begin
  Result := 'aggregated-source-package';
end;

function TAggregatedSourcePackageCommand.GetDependencies: TBuildCommandList;
begin
  // Aggregated source package has no build dependencies
  Result := TBuildCommandList.Create();
end;

function TAggregatedSourcePackageCommand.GetArchiveFileName: string;
var
  BaseName, OutputDir, Version: string;
  I: Int;
  Module: TModuleInfo;
begin
  if FSelectedModule <> '' then
  begin
    // Single-module source package: archive goes into the module's own target/ directory
    for I := 0 to FRegistry.Modules.Count - 1 do
    begin
      Module := TModuleInfo(FRegistry.Modules[I]);
      if CompareText(Module.Name, FSelectedModule) = 0 then
      begin
        OutputDir := Module.Path + DirectorySeparator + 'target';
        Version := Module.Config.Version;
        if Version = '' then
          Version := Config.Version;
        Result := OutputDir + DirectorySeparator + Module.Name + '-' + Version + '-src.zip';
        Exit;
      end;
    end;
  end;

  // Full aggregated source package: archive goes into the aggregator's target/ directory
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);
  BaseName := Config.Name;
  if BaseName = '' then
    BaseName := 'project';
  Result := OutputDir + DirectorySeparator + BaseName + '-' + Config.Version + '-src.zip';
end;

function TAggregatedSourcePackageCommand.FindFileWithVariants(const ABaseName: string): string;
const
  FileExtensions: array[0..4] of string = (
    '',           // No extension
    '.txt',
    '.md',
    '.adoc',
    '.rst'
  );
var
  Extension, FileName: string;
begin
  Result := '';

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

procedure TAggregatedSourcePackageCommand.AddDirectoryToZip(AZip: TZipBuilder; const ASourceDir, AArchivePrefix: string);
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  SourcePath, ArchivePath: string;
begin
  try
    Entries := ListDirectory(ASourceDir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    // Never bundle build output or VCS/IDE metadata. This matters when
    // a module uses <sourceDirectory>.</sourceDirectory>, where the
    // scan root is the module directory itself and would otherwise pull
    // in target/ (including any previously built source archive), .git,
    // and editor state.
    if (E.Name = 'target') or (E.Name = '.git') or (E.Name = '.hg') or
       (E.Name = '.svn') or (E.Name = '.ide') then
      Continue;

    // project.xml is added explicitly by AddModuleToArchive; skip it here
    // so a module-root scan (<sourceDirectory>.) does not duplicate it.
    if E.Name = 'project.xml' then
      Continue;

    SourcePath := ASourceDir + DirectorySeparator + E.Name;
    ArchivePath := AArchivePrefix + E.Name;

    if (E.Kind = fkDirectory) or ((E.Kind = fkSymlink) and (GetFileKind(SourcePath, True) = fkDirectory)) then
      AddDirectoryToZip(AZip, SourcePath, ArchivePath + DirectorySeparator)
    else
    begin
      TUtils.LogInfo('Adding to archive: ' + SourcePath);
      AZip.Add(SourcePath, ArchivePath);
    end;
  end;
end;

procedure TAggregatedSourcePackageCommand.AddModuleToArchive(AZip: TZipBuilder; AModule: TModuleInfo; const AArchivePrefix: string);
var
  ProjectXmlPath, SrcDir, SrcDirPath, SrcArchivePrefix, ModulePrefix, LicenseFile, ReadmeFile: string;
begin
  // Calculate module's archive path relative to aggregator
  ModulePrefix := AArchivePrefix + ExtractFileName(AModule.Path) + DirectorySeparator;

  // Add module's project.xml
  ProjectXmlPath := AModule.Path + DirectorySeparator + 'project.xml';
  if FileExists(ProjectXmlPath) then
  begin
    TUtils.LogInfo('Adding module config: ' + ProjectXmlPath);
    AZip.Add(ProjectXmlPath, ModulePrefix + 'project.xml');
  end
  else
    TUtils.LogWarning('Module project.xml not found: ' + ProjectXmlPath);

  // Add the module's configured source directory recursively.
  // The location is taken from <build><sourceDirectory> in the module's
  // project.xml (default: src/main/pascal). The archive preserves the
  // configured layout: a module using src/main/pascal lands at
  // <module>/src/main/pascal/, so the package is rebuildable as-is.
  // A value of '.' means the sources live directly in the module root,
  // in which case there is no subpath to mirror and the files land flat
  // under <module>/.
  SrcDir := TUtils.NormalizePath(AModule.Config.BuildConfig.SourceDirectory);
  if (SrcDir = '') or (SrcDir = '.') then
  begin
    SrcDirPath := AModule.Path;
    SrcArchivePrefix := ModulePrefix;
  end
  else
  begin
    SrcDirPath := AModule.Path + DirectorySeparator + SrcDir;
    SrcArchivePrefix := ModulePrefix + SrcDir + DirectorySeparator;
  end;

  if DirectoryExists(SrcDirPath) then
  begin
    TUtils.LogInfo('Adding module sources: ' + SrcDirPath);
    AddDirectoryToZip(AZip, SrcDirPath, SrcArchivePrefix);
  end
  else
    TUtils.LogWarning('Module source directory not found: ' + SrcDirPath);

  // Add module's LICENSE file (optional)
  LicenseFile := FindFileWithVariants(AModule.Path + DirectorySeparator + 'LICENSE');
  if LicenseFile = '' then
    LicenseFile := FindFileWithVariants(AModule.Path + DirectorySeparator + 'COPYING');

  if LicenseFile <> '' then
  begin
    TUtils.LogInfo('Adding module license: ' + LicenseFile);
    AZip.Add(LicenseFile, ModulePrefix + ExtractFileName(LicenseFile));
  end;

  // Add module's README file (optional)
  ReadmeFile := FindFileWithVariants(AModule.Path + DirectorySeparator + 'README');
  if ReadmeFile <> '' then
  begin
    TUtils.LogInfo('Adding module readme: ' + ReadmeFile);
    AZip.Add(ReadmeFile, ModulePrefix + ExtractFileName(ReadmeFile));
  end;
end;

function TAggregatedSourcePackageCommand.CreateAggregatedSourceArchive(const AArchiveName: string): Int;
var
  Zip: TZipBuilder;
  I: Int;
  Module: TModuleInfo;
  ArchivePrefix: string;
  ProjectXmlPath, LicenseFile, ReadmeFile: string;
begin
  Result := 0;

  // Archive prefix: <aggregator-name>-<version>/
  ArchivePrefix := Config.Name + '-' + Config.Version + DirectorySeparator;

  Zip := TZipBuilder.Create();
  try

    // Add aggregator's project.xml
    ProjectXmlPath := 'project.xml';
    if FileExists(ProjectXmlPath) then
    begin
      TUtils.LogInfo('Adding aggregator config: ' + ProjectXmlPath);
      Zip.Add(ProjectXmlPath, ArchivePrefix + ProjectXmlPath);
    end
    else
    begin
      TUtils.LogError('Aggregator project.xml not found');
      Result := 1;
      Exit;
    end;

    // Add aggregator's LICENSE file
    LicenseFile := FindFileWithVariants('LICENSE');
    if LicenseFile = '' then
      LicenseFile := FindFileWithVariants('COPYING');

    if LicenseFile <> '' then
    begin
      TUtils.LogInfo('Adding aggregator license: ' + LicenseFile);
      Zip.Add(LicenseFile, ArchivePrefix + ExtractFileName(LicenseFile));
    end
    else
      TUtils.LogInfo('Aggregator LICENSE/COPYING file not found, skipping');

    // Add aggregator's README file
    ReadmeFile := FindFileWithVariants('README');
    if ReadmeFile <> '' then
    begin
      TUtils.LogInfo('Adding aggregator readme: ' + ReadmeFile);
      Zip.Add(ReadmeFile, ArchivePrefix + ExtractFileName(ReadmeFile));
    end
    else
      TUtils.LogInfo('Aggregator README file not found, skipping');

    // Add each module's sources
    for I := 0 to FRegistry.Modules.Count - 1 do
    begin
      Module := TModuleInfo(FRegistry.Modules[I]);

      // Skip nested aggregators (should not happen in MVP, but good for future-proofing)
      if Module.Config.BuildConfig.ProjectType = ptPom then
      begin
        TUtils.LogInfo('Skipping nested aggregator module: ' + Module.Name);
        Continue;
      end;

      // Honour -m / --module selection
      if (FSelectedModule <> '') and (CompareText(Module.Name, FSelectedModule) <> 0) then
        Continue;

      AddModuleToArchive(Zip, Module, ArchivePrefix);
    end;

    // Create the archive
    if Zip.Count() = 0 then
    begin
      TUtils.LogError('No files to include in aggregated source archive');
      Result := 1;
      Exit;
    end;

    Zip.WriteTo(AArchiveName);
    TUtils.LogInfo('Created aggregated source archive: ' + AArchiveName);

  finally
    Zip.Free();
  end;
end;

function TAggregatedSourcePackageCommand.Execute: Int;
var
  ArchiveName: string;
  OutputDir: string;
begin
  Result := 0;

  if FSelectedModule <> '' then
    TUtils.LogInfo('Creating source package for module: ' + FSelectedModule)
  else
    TUtils.LogInfo('Creating aggregated source package for multi-module project...');

  // Derive archive name first; output directory follows from it
  ArchiveName := GetArchiveFileName();
  OutputDir := ExtractFilePath(ArchiveName);
  if not ForceDirectories(OutputDir) then
  begin
    TUtils.LogError('Failed to create output directory: ' + OutputDir);
    Result := 1;
    Exit;
  end;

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

  // Create the aggregated source archive
  Result := CreateAggregatedSourceArchive(ArchiveName);

  if Result = 0 then
    TUtils.LogInfo('Aggregated source package created successfully: ' + ArchiveName)
  else
    TUtils.LogError('Aggregated source package creation failed');
end;

end.
