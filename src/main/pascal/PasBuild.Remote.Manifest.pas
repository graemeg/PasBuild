{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Remote.Manifest;

interface

uses
  Classes, SysUtils, Generics.Collections, Xml.Types, Xml.Reader,
  PasBuild.Repository;

type
  { Raised when a fetched manifest contains structurally invalid or
    potentially hostile data (bad package names, versions, etc.) }
  EManifestError = class(Exception);

  TCompilerRequirement = record
    Name: string;
    MinimumVersion: string;
  end;
  TCompilerRequirementArray = array of TCompilerRequirement;

  TReleaseManifest = class
  private
    FName: string;
    FVersion: string;
    FAuthor: string;
    FLicense: string;
    FDescription: string;
    FOriginUrl: string;
    FOriginSHA256: string;
    FOriginSize: Int64;
    FCompilers: TCompilerRequirementArray;
    FDependencies: TMetadataDependencyArray;
    FPublishedAt: string;
  public
    function IsCompatibleWith(const ACompilerName: string): Boolean;
    function MinVersionFor(const ACompilerName: string): string;

    property Name: string read FName write FName;
    property Version: string read FVersion write FVersion;
    property Author: string read FAuthor write FAuthor;
    property License: string read FLicense write FLicense;
    property Description: string read FDescription write FDescription;
    property OriginUrl: string read FOriginUrl write FOriginUrl;
    property OriginSHA256: string read FOriginSHA256 write FOriginSHA256;
    property OriginSize: Int64 read FOriginSize write FOriginSize;
    property Compilers: TCompilerRequirementArray read FCompilers write FCompilers;
    property Dependencies: TMetadataDependencyArray read FDependencies write FDependencies;
    property PublishedAt: string read FPublishedAt write FPublishedAt;
  end;

  TManifestParser = class
  private
    static function GetNodeText(AParent: TXMLElement; const ATagName: string;
      const ADefault: string = ''): string;
    static procedure ParseOrigin(AOriginNode: TXMLElement; AManifest: TReleaseManifest);
    static procedure ParseCompilers(ACompilersNode: TXMLElement; AManifest: TReleaseManifest);
    static procedure ParseDependencies(ADepsNode: TXMLElement; AManifest: TReleaseManifest);
    static procedure ValidateManifest(AManifest: TReleaseManifest);
  public
    static function ParseVersionManifest(const AFilePath: string): TReleaseManifest;
    static function ParseVersionManifestFromString(const AXml: string): TReleaseManifest;
  end;

implementation

uses
  PasBuild.Utils;

{ TReleaseManifest }

function TReleaseManifest.IsCompatibleWith(const ACompilerName: string): Boolean;
var
  I: Int;
begin
  if Length(FCompilers) = 0 then
    Exit(True);

  for I := 0 to High(FCompilers) do
    if LowerCase(FCompilers[I].Name) = LowerCase(ACompilerName) then
      Exit(True);

  Result := False;
end;

function TReleaseManifest.MinVersionFor(const ACompilerName: string): string;
var
  I: Int;
begin
  Result := '';
  for I := 0 to High(FCompilers) do
    if LowerCase(FCompilers[I].Name) = LowerCase(ACompilerName) then
      Exit(FCompilers[I].MinimumVersion);
end;

{ TManifestParser }

static function TManifestParser.GetNodeText(AParent: TXMLElement;
  const ATagName: string; const ADefault: string): string;
var
  S: string;
begin
  Result := ADefault;
  if AParent = nil then
    Exit;
  S := Trim(AParent.ChildText(ATagName));
  if S <> '' then
    Result := S;
end;

static procedure TManifestParser.ParseOrigin(AOriginNode: TXMLElement;
  AManifest: TReleaseManifest);
var
  SizeStr: string;
begin
  if AOriginNode = nil then
    Exit;

  AManifest.OriginUrl := GetNodeText(AOriginNode, 'url');
  AManifest.OriginSHA256 := GetNodeText(AOriginNode, 'sha256');

  SizeStr := GetNodeText(AOriginNode, 'size');
  if SizeStr <> '' then
    AManifest.OriginSize := StrToInt64Def(SizeStr, 0)
  else
    AManifest.OriginSize := 0;
end;

static procedure TManifestParser.ParseCompilers(ACompilersNode: TXMLElement;
  AManifest: TReleaseManifest);
var
  Items: TList<TXMLElement>;
  Arr: TCompilerRequirementArray;
  I: Int;
begin
  if ACompilersNode = nil then
    Exit;

  Items := ACompilersNode.Elements('compiler');
  SetLength(Arr, Items.Count);
  for I := 0 to Items.Count - 1 do
  begin
    Arr[I].Name := GetNodeText(Items[I], 'name');
    Arr[I].MinimumVersion := GetNodeText(Items[I], 'minimumVersion');
  end;
  AManifest.Compilers := Arr;
end;

static procedure TManifestParser.ParseDependencies(ADepsNode: TXMLElement;
  AManifest: TReleaseManifest);
var
  Items: TList<TXMLElement>;
  Arr: TMetadataDependencyArray;
  I: Int;
begin
  if ADepsNode = nil then
    Exit;

  Items := ADepsNode.Elements('dependency');
  SetLength(Arr, Items.Count);
  for I := 0 to Items.Count - 1 do
  begin
    Arr[I].Name := GetNodeText(Items[I], 'name');
    Arr[I].Version := GetNodeText(Items[I], 'version');
  end;
  AManifest.Dependencies := Arr;
end;

function IsValidSha256Hex(const AValue: string): Boolean;
var
  I, B: Int;
begin
  Result := False;
  if Length(AValue) <> 64 then
    Exit;
  for I := 0 to 63 do
  begin
    B := AValue[I];
    if not (((B >= Ord('0')) and (B <= Ord('9'))) or ((B >= Ord('a')) and (B <= Ord('f'))) or
            ((B >= Ord('A')) and (B <= Ord('F')))) then
      Exit;
  end;
  Result := True;
end;
static procedure TManifestParser.ValidateManifest(AManifest: TReleaseManifest);
var
  I: Int;
begin
  if not TUtils.IsValidPackageName(AManifest.Name) then
    raise EManifestError.CreateFmt(
      'Manifest contains an invalid package name: "%s"', [AManifest.Name]);

  if not TUtils.IsValidPackageVersion(AManifest.Version) then
    raise EManifestError.CreateFmt(
      'Manifest for "%s" contains an invalid version: "%s"',
      [AManifest.Name, AManifest.Version]);

  for I := 0 to High(AManifest.Dependencies) do
  begin
    if not TUtils.IsValidPackageName(AManifest.Dependencies[I].Name) then
      raise EManifestError.CreateFmt(
        'Manifest for "%s" declares a dependency with an invalid name: "%s"',
        [AManifest.Name, AManifest.Dependencies[I].Name]);
    if not TUtils.IsValidPackageVersion(AManifest.Dependencies[I].Version) then
      raise EManifestError.CreateFmt(
        'Manifest for "%s" declares dependency "%s" with an invalid version: "%s"',
        [AManifest.Name, AManifest.Dependencies[I].Name,
         AManifest.Dependencies[I].Version]);
  end;

  if AManifest.OriginUrl = '' then
    raise EManifestError.CreateFmt(
      'Manifest for "%s:%s" has no <origin><url> - the package cannot be fetched',
      [AManifest.Name, AManifest.Version]);

  // Without a checksum the downloaded archive would be used with no
  // integrity verification at all, so sha256 is mandatory
  if not IsValidSha256Hex(AManifest.OriginSHA256) then
    raise EManifestError.CreateFmt(
      'Manifest for "%s:%s" has a missing or malformed <origin><sha256> ' +
      '(must be 64 hexadecimal characters)',
      [AManifest.Name, AManifest.Version]);
end;

{ The manifest in the XML text AXml, validated. }
function ParseManifestXml(const AXml: string): TReleaseManifest;
var
  Root: TXMLElement;
begin
  Result := TReleaseManifest.Create();
  Root := GetXML(AXml).Root;
  if Root = nil then
    raise EManifestError.Create('Manifest has no root element');

  Result.Name := TManifestParser.GetNodeText(Root, 'name');
  Result.Version := TManifestParser.GetNodeText(Root, 'version');
  Result.Author := TManifestParser.GetNodeText(Root, 'author');
  Result.License := TManifestParser.GetNodeText(Root, 'license');
  Result.Description := TManifestParser.GetNodeText(Root, 'description');
  Result.PublishedAt := TManifestParser.GetNodeText(Root, 'publishedAt');

  TManifestParser.ParseOrigin(Root.Find('origin'), Result);
  TManifestParser.ParseCompilers(Root.Find('compilers'), Result);
  TManifestParser.ParseDependencies(Root.Find('dependencies'), Result);
  TManifestParser.ValidateManifest(Result);
end;

static function TManifestParser.ParseVersionManifest(
  const AFilePath: string): TReleaseManifest;
begin
  Result := ParseManifestXml(ReadFile(AFilePath));
end;

static function TManifestParser.ParseVersionManifestFromString(
  const AXml: string): TReleaseManifest;
begin
  Result := ParseManifestXml(AXml);
end;

end.
