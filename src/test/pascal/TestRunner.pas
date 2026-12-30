{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

program TestRunner;

{ The Blaise test runner. }

uses
  blaise.testing, blaise.testing.runner.text,
  PasBuild.Test.Types.MultiModule,
  PasBuild.Test.Types.Remote,
  PasBuild.Test.Utils.Console,
  PasBuild.Test.Crypto.SHA256,
  PasBuild.Test.Config.MultiModule,
  PasBuild.Test.ModuleDiscovery,
  PasBuild.Test.Utils,
  PasBuild.Test.Repository,
  PasBuild.Test.Config.Dependencies,
  PasBuild.Test.Dependencies,
  PasBuild.Test.Integration.Dependencies,
  PasBuild.Test.Command.DependencyTree,
  PasBuild.Test.Command.Resolve,
  PasBuild.Test.Command.Test,
  PasBuild.Test.NestedAggregator,
  PasBuild.Test.Plugin,
  PasBuild.Test.Bootstrap,
  PasBuild.Test.UpToDate,
  PasBuild.Test.ProcessResources,
  PasBuild.Test.SourceDateEpoch,
  PasBuild.Test.Command.SourcePackage,
  PasBuild.Test.FindProjectRoot,
  PasBuild.Test.Settings,
  PasBuild.Test.Config.ProjectMetadata,
  PasBuild.Test.Remote.Registry,
  PasBuild.Test.Remote.Manifest,
  PasBuild.Test.Remote,
  PasBuild.Test.Remote.Builder,
  PasBuild.Test.Command.Publish,
  PasBuild.Test.Forge,
  PasBuild.Test.ProjectFlattener,
  PasBuild.Test.Compiler.Blaise,
  PasBuild.Test.Compiler.FPC,
  PasBuild.Test.Compilers,
  PasBuild.Test.Init,
  PasBuild.Test.CLI,
  PasBuild.Test.UnknownProfiles,
  PasBuild.Test.Command.Install,
  PasBuild.Test.Reactor.Parallel;



begin
  Halt(RunAll());
end.
