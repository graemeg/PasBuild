{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Bootstrap;

interface

uses
  Classes, SysUtils, StrUtils, IO.Files,
  PasBuild.Types,
  PasBuild.Utils;

type
  { Bootstrap program generator for library projects }
  TBootstrapGenerator = class
  public
    static function GenerateBootstrapProgram(
      AConfig: TProjectConfig;
      const AOutputPath: string;
      AActiveDefines: TStringList
    ): Boolean;
    static function ParseUnitName(const AFilePath: string): string;
  private
    static function DiscoverUnits(
      const ABasePath: string;
      AUnitPaths: TConditionalPathList;
      AManualMode: Boolean;
      AActiveDefines: TStringList
    ): TStringList;
  end;

implementation

{ TBootstrapGenerator }

{ ALine after the first AMarker in it, trimmed; False (ALine unchanged)
  when AMarker is not there. }
function SkipPast(var ALine: string; const AMarker: string): Boolean;
var
  At: Int;
begin
  At := Pos(AMarker, ALine);
  Result := At >= 0;
  if Result then
    ALine := Trim(Copy(ALine, At + Length(AMarker), Length(ALine) - At - Length(AMarker)));
end;

{ ALine without a trailing ';', trimmed. }
function WithoutSemicolon(const ALine: string): string;
begin
  Result := ALine;
  if EndsStr(';', Result) then
    Result := Copy(Result, 0, Length(Result) - 1);
  Result := Trim(Result);
end;

static function TBootstrapGenerator.ParseUnitName(const AFilePath: string): string;
var
  Lines: TStringList;
  Line, LineLower: string;
  InBraceComment: Boolean;
  InParenComment: Boolean;
  UnitKeyFound: Boolean;
  I: Int;
begin
  Result := '';

  if not FileExists(AFilePath) then
    Exit;

  Lines := TStringList.Create();
  try
    Lines.Text := ReadFile(AFilePath);
  except
    // If we can't read the file, skip it
    Exit;
  end;

  InBraceComment := False;
  InParenComment := False;
  UnitKeyFound := False;

  // Read lines looking for "unit <name>;"
  I := 0;
  while (I < Lines.Count) and (Result = '') do
  begin
    Line := Trim(Lines[I]);
    I := I + 1;

    // Skip empty lines
    if Line = '' then
      Continue;

    // Inside a multi-line { ... } comment
    if InBraceComment then
    begin
      if not SkipPast(Line, '}') then
        Continue;  // Still inside comment block
      InBraceComment := False;
      if Line = '' then
        Continue;
    end;

    // Inside a multi-line (* ... *) comment
    if InParenComment then
    begin
      if not SkipPast(Line, '*)') then
        Continue;
      InParenComment := False;
      if Line = '' then
        Continue;
    end;

    // A comment starting the line: one-line (removed) or the start of a block
    if StartsStr('{', Line) then
    begin
      if not SkipPast(Line, '}') then
      begin
        InBraceComment := True;
        Continue;
      end;
      if Line = '' then
        Continue;
    end;

    if StartsStr('(*', Line) then
    begin
      if not SkipPast(Line, '*)') then
      begin
        InParenComment := True;
        Continue;
      end;
      if Line = '' then
        Continue;
    end;

    // Skip single-line // comments
    if StartsStr('//', Line) then
      Continue;

    // If we previously saw "unit" on its own line, this line is the name
    if UnitKeyFound then
      Result := WithoutSemicolon(Line)
    else
    begin
      LineLower := LowerCase(Line);
      // "unit" alone on a line (name on the next line)
      if LineLower = 'unit' then
        UnitKeyFound := True
      // "unit <name>;" on the same line
      else if StartsStr('unit ', LineLower) then
        Result := WithoutSemicolon(Copy(Line, 5, Length(Line) - 5));
    end;
  end;
end;

static function TBootstrapGenerator.DiscoverUnits(
  const ABasePath: string;
  AUnitPaths: TConditionalPathList;
  AManualMode: Boolean;
  AActiveDefines: TStringList
): TStringList;
var
  AllDirs, Units: TStringList;
  Dir, Name, DiscoveredUnit: string;
  Names: TStringList;
  ConditionalPath: TConditionalPath;
  I: Int;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;

  Units := TStringList.Create();
  try
    if AManualMode then
    begin
      // Manual mode: Only check explicitly listed paths
      Units.Add(ExcludeTrailingPathDelimiter(ABasePath));  // Base directory

      for I := 0 to AUnitPaths.Count - 1 do
      begin
        ConditionalPath := AUnitPaths[I];
        if TUtils.IsConditionMet(ConditionalPath.Condition, AActiveDefines) then
          Units.Add(ABasePath + DirectorySeparator + TUtils.NormalizePath(ConditionalPath.Path));
      end;
    end
    else
    begin
      // Auto-scan mode: Scan all directories with conditional filtering
      AllDirs := TUtils.ScanForUnitPathsFiltered(ABasePath, AUnitPaths, AActiveDefines);
      try
        Units.Add(ExcludeTrailingPathDelimiter(ABasePath));  // Base directory
        Units.AddStrings(AllDirs);
      finally
        AllDirs.Free();
      end;
    end;

    // Scan each directory for unit sources: .pas, and FPC's own .pp.
    // A program (.lpr, or a .pas/.pp holding one) has no unit name.
    for Dir in Units do
    begin
      Names := TUtils.ListNames(Dir, False);
      for Name in Names do
        if EndsText('.pas', Name) or EndsText('.pp', Name) then
        begin
          DiscoveredUnit := ParseUnitName(IncludeTrailingPathDelimiter(Dir) + Name);
          if DiscoveredUnit <> '' then
            Result.Add(DiscoveredUnit);
        end;
    end;
  finally
    Units.Free();
  end;
end;

static function TBootstrapGenerator.GenerateBootstrapProgram(
  AConfig: TProjectConfig;
  const AOutputPath: string;
  AActiveDefines: TStringList
): Boolean;
var
  Units, FilteredUnits: TStringList;
  BootstrapCode: string;
  CurrentUnitName: string;
  I: Int;
  BasePath: string;
begin
  Result := False;

  TUtils.LogInfo('Generating bootstrap program for library...');

  // Discover all units
  BasePath := TUtils.NormalizePath(AConfig.BuildConfig.SourceDirectory);
  Units := DiscoverUnits(
    BasePath,
    AConfig.BuildConfig.UnitPaths,
    AConfig.BuildConfig.ManualUnitPaths,
    AActiveDefines
  );

  try
    // Apply bootstrapExclude filter
    FilteredUnits := TStringList.Create();
    try
      for I := 0 to Units.Count - 1 do
      begin
        CurrentUnitName := Units[I];
        if AConfig.BuildConfig.BootstrapExclude.IndexOf(CurrentUnitName) < 0 then
          FilteredUnits.Add(CurrentUnitName);
      end;

      if FilteredUnits.Count = 0 then
      begin
        TUtils.LogWarning('No units found for bootstrap program');
        Exit;
      end;

      TUtils.LogInfo('Discovered ' + IntToStr(FilteredUnits.Count) + ' units');

      // Generate bootstrap program code
      BootstrapCode := 'program bootstrap_program;' + LineEnding +
                       LineEnding +
                       '{$mode objfpc}{$H+}' + LineEnding +
                       LineEnding +
                       '{ Auto-generated bootstrap program for library compilation }' + LineEnding +
                       '{ Generated by PasBuild - DO NOT EDIT }' + LineEnding +
                       LineEnding +
                       'uses' + LineEnding;

      for I := 0 to FilteredUnits.Count - 1 do
      begin
        CurrentUnitName := FilteredUnits[I];
        if I < FilteredUnits.Count - 1 then
          BootstrapCode := BootstrapCode + '  ' + CurrentUnitName + ',' + LineEnding
        else
          BootstrapCode := BootstrapCode + '  ' + CurrentUnitName + ';' + LineEnding;
      end;

      BootstrapCode := BootstrapCode + LineEnding +
                       'begin' + LineEnding +
                       '  WriteLn(''Library bootstrap compilation successful: ' + AConfig.Name + ''');' + LineEnding +
                       'end.' + LineEnding;

      // Write to file
      try
        TUtils.WriteFileIfDifferent(AOutputPath, BootstrapCode);

        TUtils.LogInfo('Bootstrap program generated: ' + AOutputPath);
        Result := True;
      except
        on E: Exception do
        begin
          TUtils.LogError('Failed to write bootstrap program: ' + E.Message);
          Result := False;
        end;
      end;
    finally
      FilteredUnits.Free();
    end;

  finally
    Units.Free();
  end;
end;

end.
