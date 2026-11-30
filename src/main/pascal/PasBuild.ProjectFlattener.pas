{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.ProjectFlattener;

{ Produces a self-contained project.xml for a module of a multi-module
  project. A module normally relies on its aggregator: it may omit <version>
  (inherited) and refer to siblings through <moduleDependencies>. Neither
  works once the module is shipped on its own, as in a published source
  archive, so the flattened form:

  - writes the effective (inherited) <version> when the module omits it,
    and likewise <author>, <license> and <repoUrl>;
  - replaces <moduleDependencies> with <dependencies> entries naming the
    published package and version of each library sibling;
  - drops dependencies on non-library siblings (applications, tools): those
    only order the reactor build and are never needed by consumers. }

interface

uses
  Classes, SysUtils,
  PasBuild.Types;

type
  { Raised when a module dependency cannot be resolved in the registry }
  EModuleDependencyError = class(Exception);

  TProjectFlattener = class
  public
    { Translate AConfig.ModuleDependencies into published package names and
      versions (appended to ANames/AVersions). Non-library siblings are
      skipped. Raises EModuleDependencyError for unknown modules, or when
      module dependencies exist but ARegistry is nil. }
    static procedure ResolveModuleDependencies(AConfig: TProjectConfig;
      ARegistry: TModuleRegistry; ANames, AVersions: TStringList);

    { Return the flattened form of AXml (the module's project.xml text) }
    static function FlattenProjectXml(const AXml: string;
      AConfig: TProjectConfig; ARegistry: TModuleRegistry): string;
  end;

implementation

uses
  Generics.Collections, Xml.Types, Xml.Reader,
  PasBuild.Utils;

{ The index among AParent's children of its first element named AName; -1
  when there is none. }
function IndexOfElement(AParent: TXMLElement; const AName: string): Int;
var
  I: Int;
begin
  for I := 0 to AParent.Count - 1 do
    if (AParent.Items[I] is TXMLElement) and (TXMLElement(AParent.Items[I]).Name = AName) then
      Exit(I);
  Result := -1;
end;

{ Insert <AName>AValue</AName> into ARoot after the last of the elements
  named in AAnchors that is present (at the end when none is). }
procedure InsertElementAfter(ARoot: TXMLElement; const AAnchors: array of string;
  const AName, AValue: string);
var
  At, I, K: Int;
  After: TList<TXMLNode>;
begin
  At := -1;
  for K := 0 to High(AAnchors) do
  begin
    I := IndexOfElement(ARoot, AAnchors[K]);
    if I > At then
      At := I;
  end;
  After := TList<TXMLNode>.Create();
  if At >= 0 then
    while ARoot.Count > At + 1 do
      After.Add(ARoot.Extract(At + 1));
  ARoot.AddElement(AName, AValue);
  for I := 0 to After.Count - 1 do
    ARoot.Add(After[I]);
end;

{ TProjectFlattener }

static procedure TProjectFlattener.ResolveModuleDependencies(
  AConfig: TProjectConfig; ARegistry: TModuleRegistry;
  ANames, AVersions: TStringList);
var
  I: Int;
  Module: TModuleInfo;
begin
  for I := 0 to AConfig.ModuleDependencies.Count - 1 do
  begin
    if ARegistry = nil then
      raise EModuleDependencyError.CreateFmt(
        '"%s" declares module dependency "%s" but no module registry is ' +
        'available to resolve it.',
        [AConfig.Name, AConfig.ModuleDependencies[I]]);

    Module := ARegistry.FindModuleByName(AConfig.ModuleDependencies[I]);
    if Module = nil then
      raise EModuleDependencyError.CreateFmt(
        '"%s": module dependency "%s" was not found in this project.',
        [AConfig.Name, AConfig.ModuleDependencies[I]]);

    if Module.Config.BuildConfig.ProjectType <> ptLibrary then
    begin
      TUtils.LogInfo('Omitting build-order-only module dependency "' +
        AConfig.ModuleDependencies[I] + '" (not a library)');
      Continue;
    end;

    ANames.Add(Module.Config.Name);
    AVersions.Add(Module.Config.Version);
  end;
end;

static function TProjectFlattener.FlattenProjectXml(const AXml: string;
  AConfig: TProjectConfig; ARegistry: TModuleRegistry): string;
var
  Doc: TXMLDocument;
  Root, Deps, Dep, Compilers, Compiler: TXMLElement;
  Names, Versions: TStringList;
  I: Int;
begin
  Names := TStringList.Create();
  Versions := TStringList.Create();

  // Resolve first so an unresolvable dependency fails before any output
  ResolveModuleDependencies(AConfig, ARegistry, Names, Versions);

  Doc := GetXML(AXml);
  Root := Doc.Root;

  // Inherited version, placed after <name>
  if IndexOfElement(Root, 'version') < 0 then
    InsertElementAfter(Root, ['name'], 'version', AConfig.Version);

  // Inherited metadata, after the version: a published module's archive
  // and registry entry need them
  if (IndexOfElement(Root, 'author') < 0) and AConfig.AuthorDeclared then
    InsertElementAfter(Root, ['name', 'version'], 'author', AConfig.Author);
  if (IndexOfElement(Root, 'license') < 0) and AConfig.LicenseDeclared then
    InsertElementAfter(Root, ['name', 'version', 'author'], 'license', AConfig.License);
  if (IndexOfElement(Root, 'repoUrl') < 0) and (AConfig.RepoUrl <> '') then
    InsertElementAfter(Root, ['name', 'version', 'author', 'license'], 'repoUrl',
      AConfig.RepoUrl);

  // Inherited compilers: what the aggregator declares for its modules
  if (IndexOfElement(Root, 'compilers') < 0) and (Length(AConfig.Compilers) > 0) then
  begin
    Compilers := Root.AddElement('compilers');
    for I := 0 to High(AConfig.Compilers) do
    begin
      Compiler := Compilers.AddElement('compiler');
      Compiler.AddElement('name', AConfig.Compilers[I].Name);
      if AConfig.Compilers[I].MinimumVersion <> '' then
        Compiler.AddElement('minimumVersion', AConfig.Compilers[I].MinimumVersion);
    end;
  end;

  // Module dependencies become package dependencies
  I := IndexOfElement(Root, 'moduleDependencies');
  if I >= 0 then
    Root.Delete(I);

  if Names.Count > 0 then
  begin
    Deps := Root.Find('dependencies');
    if Deps = nil then
      Deps := Root.AddElement('dependencies');
    for I := 0 to Names.Count - 1 do
    begin
      Dep := Deps.AddElement('dependency');
      Dep.AddElement('name', Names[I]);
      Dep.AddElement('version', Versions[I]);
    end;
  end;

  Result := Doc.FormatXML() + LineEnding;
end;

end.
