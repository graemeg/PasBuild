{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.ProcessTestResources;

interface

uses
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Command;

type
  { Command to process test resources (copy + optional filtering) }
  TProcessTestResourcesCommand = class(TBuildCommand)
  private
    FResourcesConfig: TResourcesConfig;
    FTargetDir: string;

    function ProcessFile(const ASourceFile, ARelativePath: string): Boolean;
    function ApplyFiltering(const AContent: string): string;
    procedure CopyResources(const ASourceDir, ATargetDir: string);
  public
    constructor Create(AConfig: TProjectConfig; AResourcesConfig: TResourcesConfig; const ATargetDir: string); reintroduce;

    function GetName: string; override;
    function Execute: Int; override;
  end;

implementation

uses
  PasBuild.Utils,
  StrUtils, IO.Files;

{ TProcessTestResourcesCommand }

constructor TProcessTestResourcesCommand.Create(AConfig: TProjectConfig; AResourcesConfig: TResourcesConfig; const ATargetDir: string);
begin
  inherited Create(AConfig, nil);
  FResourcesConfig := AResourcesConfig;
  FTargetDir := ATargetDir;
end;

function TProcessTestResourcesCommand.GetName: string;
begin
  Result := 'process-test-resources';
end;

function TProcessTestResourcesCommand.ApplyFiltering(const AContent: string): string;
begin
  Result := AContent;

  // Replace project variables
  Result := ReplaceAll(Result, '${project.name}', Config.Name);
  Result := ReplaceAll(Result, '${project.version}', Config.Version);
  Result := ReplaceAll(Result, '${project.author}', Config.Author);
  Result := ReplaceAll(Result, '${project.license}', Config.License);

  // Replace build-time variables (ISO-8601 format)
  Result := ReplaceAll(Result, '${build.date}', TUtils.BuildDateStamp());
  Result := ReplaceAll(Result, '${build.time}', TUtils.BuildTimeOfDay());
  Result := ReplaceAll(Result, '${build.timestamp}', TUtils.BuildTimestamp());
end;

function TProcessTestResourcesCommand.ProcessFile(const ASourceFile, ARelativePath: string): Boolean;
var
  TargetFile, TargetDir: string;
begin
  Result := False;

  TargetFile := IncludeTrailingPathDelimiter(FTargetDir) + ARelativePath;

  // Create target directory if needed
  TargetDir := ExtractFilePath(TargetFile);
  if not DirectoryExists(TargetDir) then
  begin
    if not ForceDirectories(TargetDir) then
    begin
      TUtils.LogError('Failed to create directory: ' + TargetDir);
      Exit;
    end;
  end;

  try
    if FResourcesConfig.Filtering then
      // Read file, apply filtering, write to target when it differs
      TUtils.WriteFileIfDifferent(TargetFile, ApplyFiltering(ReadFile(ASourceFile)))
    else
      // Simple copy without filtering
      TUtils.CopyFileIfDifferent(ASourceFile, TargetFile);
    Result := True;
  except
    on E: Exception do
    begin
      TUtils.LogError('Failed to process test resource ' + ARelativePath + ': ' + E.Message);
      Exit;
    end;
  end;
end;

procedure TProcessTestResourcesCommand.CopyResources(const ASourceDir, ATargetDir: string);
var
  Names: TStringList;
  SourcePath, Path, RelativePath: string;
  I: Int;
begin
  SourcePath := IncludeTrailingPathDelimiter(ASourceDir);

  // Subdirectories first are not needed: order follows the sorted listing
  Names := TUtils.ListNames(ASourceDir, True);
  for I := 0 to Names.Count - 1 do
    CopyResources(SourcePath + Names[I], ATargetDir);

  Names := TUtils.ListNames(ASourceDir, False);
  for I := 0 to Names.Count - 1 do
  begin
    Path := SourcePath + Names[I];
    // Path relative to the resources root
    RelativePath := Copy(Path, Length(FResourcesConfig.Directory) + 1,
      Length(Path) - Length(FResourcesConfig.Directory) - 1);

    if ProcessFile(Path, RelativePath) then
    begin
      if FVerbose then
      begin
        if FResourcesConfig.Filtering then
          TUtils.LogInfo('  Filtered: ' + RelativePath)
        else
          TUtils.LogInfo('  Copied: ' + RelativePath);
      end;
    end;
  end;
end;

function TProcessTestResourcesCommand.Execute: Int;
var
  SourceDir: string;
begin
  Result := 1; // Assume failure

  SourceDir := FResourcesConfig.Directory;

  // Check if source directory exists
  if not DirectoryExists(SourceDir) then
  begin
    TUtils.LogInfo('No test resources directory found (' + SourceDir + '), skipping');
    Result := 0; // Not an error, just nothing to do
    Exit;
  end;

  TUtils.LogInfo('Processing test resources from ' + SourceDir + '...');
  if FResourcesConfig.Filtering then
    TUtils.LogInfo('  Filtering enabled');

  // Copy resources
  CopyResources(SourceDir, FTargetDir);

  TUtils.LogInfo('Test resources processed successfully');
  Result := 0;
end;

end.
