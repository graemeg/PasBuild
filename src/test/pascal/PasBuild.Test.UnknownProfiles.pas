{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

// An unknown profile is a warning, not an error (docs/design.adoc, Profile
// System), but the warning scrolls away among the compiler output (GH #19).
// PasBuild therefore remembers each one, with the projects it was missing
// from, and repeats them once the goal has finished.

unit PasBuild.Test.UnknownProfiles;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.Types,
  PasBuild.Utils,
  PasBuild.Compiler.FPC,
  PasBuild.Command.Compile;

type
  TCompileCommandProfileProbe = class(TCompileCommand)
  public
    function ExposedBuildCommand(const ASourcePath: string): string;
  end;

  TTestUnknownProfiles = class(TTestCase)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNothingNotedGivesNoSummary;
    procedure TestOneProfileOneProject;
    procedure TestSameProfileTwiceInOneProjectIsNotedOnce;
    procedure TestProjectsMissingAProfileAreListedTogether;
    procedure TestEachProfileHasItsOwnLine;
    procedure TestCompileNotesAnUnknownProfile;
    procedure TestCompileDoesNotNoteAKnownProfile;
  end;

implementation

function TCompileCommandProfileProbe.ExposedBuildCommand(const ASourcePath: string): string;
begin
  Result := BuildCompilerCommand(ASourcePath);
end;

procedure TTestUnknownProfiles.SetUp;
begin
  TUtils.ClearUnknownProfiles();
end;

procedure TTestUnknownProfiles.TearDown;
begin
  TUtils.ClearUnknownProfiles();
end;

procedure TTestUnknownProfiles.TestNothingNotedGivesNoSummary;
begin
  AssertEquals(0, TUtils.UnknownProfileSummary().Count);
end;

procedure TTestUnknownProfiles.TestOneProfileOneProject;
var
  Lines: TStringList;
begin
  TUtils.NoteUnknownProfile('relase', 'myapp');
  Lines := TUtils.UnknownProfileSummary();
  AssertEquals(1, Lines.Count);
  AssertEquals('Profile "relase" is not defined in: myapp (ignored)', Lines[0]);
end;

procedure TTestUnknownProfiles.TestSameProfileTwiceInOneProjectIsNotedOnce;
var
  Lines: TStringList;
begin
  { compile and test-compile both build a compiler command }
  TUtils.NoteUnknownProfile('relase', 'myapp');
  TUtils.NoteUnknownProfile('relase', 'myapp');
  Lines := TUtils.UnknownProfileSummary();
  AssertEquals(1, Lines.Count);
  AssertEquals('Profile "relase" is not defined in: myapp (ignored)', Lines[0]);
end;

procedure TTestUnknownProfiles.TestProjectsMissingAProfileAreListedTogether;
var
  Lines: TStringList;
begin
  TUtils.NoteUnknownProfile('unix', 'core');
  TUtils.NoteUnknownProfile('unix', 'widgets');
  Lines := TUtils.UnknownProfileSummary();
  AssertEquals(1, Lines.Count);
  AssertEquals('Profile "unix" is not defined in: core, widgets (ignored)', Lines[0]);
end;

procedure TTestUnknownProfiles.TestEachProfileHasItsOwnLine;
var
  Lines: TStringList;
begin
  TUtils.NoteUnknownProfile('relase', 'myapp');
  TUtils.NoteUnknownProfile('dbug', 'myapp');
  Lines := TUtils.UnknownProfileSummary();
  AssertEquals(2, Lines.Count);
  AssertEquals('Profile "relase" is not defined in: myapp (ignored)', Lines[0]);
  AssertEquals('Profile "dbug" is not defined in: myapp (ignored)', Lines[1]);
end;

procedure TTestUnknownProfiles.TestCompileNotesAnUnknownProfile;
var
  Config: TProjectConfig;
  ProfileIds: TStringList;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  Config := TProjectConfig.Create();
  Config.Name := 'myapp';
  ProfileIds := TStringList.Create();
  ProfileIds.Add('relase');
  TCompileCommandProfileProbe.Create(Config, ProfileIds).ExposedBuildCommand('src/main/pascal/Main.pas');
  AssertEquals(1, TUtils.UnknownProfileSummary().Count);
  AssertEquals('Profile "relase" is not defined in: myapp (ignored)',
    TUtils.UnknownProfileSummary()[0]);
end;

procedure TTestUnknownProfiles.TestCompileDoesNotNoteAKnownProfile;
var
  Config: TProjectConfig;
  ProfileIds: TStringList;
  Profile: TProfile;
begin
  TUtils.SetCompilerBackend(TFPCBackend.Create('fpc'));
  Config := TProjectConfig.Create();
  Config.Name := 'myapp';
  Profile := TProfile.Create();
  Profile.Id := 'release';
  Config.Profiles.Add(Profile);
  ProfileIds := TStringList.Create();
  ProfileIds.Add('release');
  TCompileCommandProfileProbe.Create(Config, ProfileIds).ExposedBuildCommand('src/main/pascal/Main.pas');
  AssertEquals(0, TUtils.UnknownProfileSummary().Count);
end;

initialization
  RegisterTest(TTestUnknownProfiles);

end.
