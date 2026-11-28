{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

program TestRunner;

{ The Blaise test runner.  During the port (docs/blaise-port.adoc) it lists
  the test units ported so far; the rest are listed below, still in FPCUnit
  form, and move up as their units are ported. }

uses
  blaise.testing, blaise.testing.runner.text,
  PasBuild.Test.Types.MultiModule,
  PasBuild.Test.Types.Remote,
  PasBuild.Test.Utils.Console,
  PasBuild.Test.Crypto.SHA256;

{ Not yet ported:
  PasBuild.Test.Config.MultiModule
  PasBuild.Test.ModuleDiscovery
  PasBuild.Test.Utils
  PasBuild.Test.Repository
  PasBuild.Test.Config.Dependencies
  PasBuild.Test.Dependencies
  PasBuild.Test.Integration.Dependencies
  PasBuild.Test.Command.DependencyTree
  PasBuild.Test.Command.Resolve
  PasBuild.Test.Command.Test
  PasBuild.Test.NestedAggregator
  PasBuild.Test.Plugin
  PasBuild.Test.Bootstrap
  PasBuild.Test.ProcessResources
  PasBuild.Test.Command.SourcePackage
  PasBuild.Test.FindProjectRoot
  PasBuild.Test.Settings
  PasBuild.Test.Config.ProjectMetadata
  PasBuild.Test.Remote.Registry
  PasBuild.Test.Remote.Manifest
  PasBuild.Test.Remote
  PasBuild.Test.Remote.Builder
  PasBuild.Test.Command.Publish
  PasBuild.Test.Forge
  PasBuild.Test.ProjectFlattener
  PasBuild.Test.Compiler.Blaise
  PasBuild.Test.Command.Install
}

begin
  Halt(RunAll());
end.
