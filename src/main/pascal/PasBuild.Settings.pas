{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Settings;

interface

uses
  Classes, SysUtils, StrUtils, Generics.Collections, Xml.Types, Xml.Reader,
  PasBuild.Types;

type
  TSettings = class
  private
    FRepositories: TRepositoryList;
    FOfflineMode: Boolean;
    FConnectTimeout: Int;
    FReadTimeout: Int;
    FCompilerPaths: TDictionary<string, string>;
  public
    constructor Create;
    destructor Destroy; override;

    property Repositories: TRepositoryList read FRepositories;
    property OfflineMode: Boolean read FOfflineMode write FOfflineMode;
    property ConnectTimeout: Int read FConnectTimeout write FConnectTimeout;
    property ReadTimeout: Int read FReadTimeout write FReadTimeout;
    { Where this machine's compilers are, as name=path ('blaise' =
      '/opt/blaise/bin/blaise'): <compilers><compiler><name/><path/>.  A
      project that declares a compiler with no path here finds it on the
      PATH by name. }
    property CompilerPaths: TDictionary<string, string> read FCompilerPaths;
  end;

  TSettingsLoader = class
  private
    static function GetNodeText(AParent: TXMLElement; const ATagName: string;
      const ADefault: string = ''): string;
    static procedure ParseRepositories(ANode: TXMLElement; ASettings: TSettings);
    static procedure ParseHttp(ANode: TXMLElement; ASettings: TSettings);
    static procedure ParseCompilerPaths(ANode: TXMLElement; ASettings: TSettings);
  public
    static function LoadSettings(const AFilePath: string): TSettings;
    static function GetDefaultPath: string;
  end;

implementation

{ TSettings }

constructor TSettings.Create;
begin
  inherited Create();
  FRepositories := TRepositoryList.Create();
  FOfflineMode := False;
  FConnectTimeout := 30;
  FReadTimeout := 60;
  FCompilerPaths := TDictionary<string, string>.Create();
end;

destructor TSettings.Destroy;
begin
  FRepositories.Free();
  inherited Destroy();
end;

{ TSettingsLoader }

static function TSettingsLoader.GetNodeText(AParent: TXMLElement;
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

static procedure TSettingsLoader.ParseRepositories(ANode: TXMLElement;
  ASettings: TSettings);
var
  Repo: TXMLElement;
  Id, Url: string;
begin
  if ANode = nil then
    Exit;

  for Repo in ANode.Elements('repository') do
  begin
    Id := GetNodeText(Repo, 'id');
    Url := GetNodeText(Repo, 'url');
    if (Id <> '') and (Url <> '') then
      ASettings.Repositories.Add(TRepositoryInfo.Create(Id, Url));
  end;
end;

{ AValue as a whole number in AResult; False when it is not one. }
function TryParseInt(const AValue: string; out AResult: Int): Boolean;
begin
  AResult := StrToIntDef(AValue, Low(Int));
  Result := (AResult <> Low(Int)) or (Trim(AValue) = IntToStr(Low(Int)));
end;

static procedure TSettingsLoader.ParseHttp(ANode: TXMLElement;
  ASettings: TSettings);
var
  Value: string;
  IntValue: Int;
begin
  if ANode = nil then
    Exit;

  Value := GetNodeText(ANode, 'connectTimeout');
  if (Value <> '') and TryParseInt(Value, IntValue) then
    ASettings.ConnectTimeout := IntValue;

  Value := GetNodeText(ANode, 'readTimeout');
  if (Value <> '') and TryParseInt(Value, IntValue) then
    ASettings.ReadTimeout := IntValue;
end;

static function TSettingsLoader.LoadSettings(const AFilePath: string): TSettings;
var
  Doc: TXMLDocument;
  Root: TXMLElement;
begin
  Result := TSettings.Create();

  if not FileExists(AFilePath) then
    Exit;

  Doc := GetXML(ReadFile(AFilePath));
  Root := Doc.Root;
  if Root = nil then
    Exit;

  ParseRepositories(Root.Find('repositories'), Result);

  if LowerCase(GetNodeText(Root, 'offlineMode')) = 'true' then
    Result.OfflineMode := True;

  ParseHttp(Root.Find('http'), Result);
  ParseCompilerPaths(Root.Find('compilers'), Result);
end;

static procedure TSettingsLoader.ParseCompilerPaths(ANode: TXMLElement; ASettings: TSettings);
var
  Element: TXMLElement;
  Name, Path: string;
begin
  if ANode = nil then
    Exit;
  for Element in ANode.Elements('compiler') do
  begin
    Name := LowerCase(GetNodeText(Element, 'name'));
    Path := GetNodeText(Element, 'path');
    { a path written from the home directory, as in a shell }
    if Path = '~' then
      Path := GetUserDir()
    else if StartsStr('~/', Path) or StartsStr('~\', Path) then
      Path := GetUserDir() + Copy(Path, 2, Length(Path) - 2);
    if (Name <> '') and (Path <> '') then
      ASettings.CompilerPaths[Name] := Path;
  end;
end;

static function TSettingsLoader.GetDefaultPath: string;
begin
  Result := GetUserDir() + '.pasbuild' +
    DirectorySeparator + 'settings.xml';
end;

end.
