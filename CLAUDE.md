# PasBuild — Claude Code Instructions

## Project Summary

PasBuild is a Maven-inspired build automation tool for Pascal projects (FPC and Blaise compilers).
It is written in Blaise (ported from FPC on 2026-11-28: `docs/blaise-port.adoc`),
self-hosting (builds itself), and follows convention-over-configuration with
a goal-based lifecycle.  It still builds FPC projects: only PasBuild itself
needs Blaise.

- **Language**: Blaise (0-based UTF-8 strings, ARC, `static` members; see the
  Blaise repository's `docs/language-rationale.adoc`).  Minimum Blaise 0.17.0
- **Testing**: `blaise.testing` (`TestRunner.pas`, `<framework>blaise</framework>`)
- **License**: BSD-3-Clause
- **Author**: Graeme Geldenhuys
- **Current version**: 1.13.0-SNAPSHOT (v1.12.0 released 2026-12-21)

---

## Build and Test Commands

**Compiler:** PasBuild itself is built with Blaise.  The shell environment
sets `PASBUILD_COMPILER` to the Blaise compiler, so the commands below work
as they are.  project.xml declares Blaise (`<compilers>`), which also makes
PasBuild choose it without `--compiler`.  PasBuild's default for projects
that declare nothing remains `fpc`.

```bash
# Build PasBuild itself
pasbuild compile

# Compile tests only
pasbuild test-compile

# Run tests (compiled binary lives in target/; blaise.testing options)
cd target && ./TestRunner                       # all tests
cd target && ./TestRunner --suite TTestRemoteClientCreate

# Without a PasBuild: build and run the tests with Blaise directly
extras/blaise-port/test.sh

# Build with a profile
pasbuild compile -p release
pasbuild compile -p debug

# Multi-module build
pasbuild compile          # all modules
pasbuild compile -m mylib # selected module + its dependencies
```

### Bootstrap (first-time, before pasbuild exists)

```bash
mkdir -p target
cp src/main/resources/version.inc src/main/resources/build-date.inc target/
blaise --source src/main/pascal/PasBuild.pas --unit-path src/main/pascal \
  --unit-cache target/units --output target/pasbuild
./target/pasbuild compile   # rebuild with the real version (project.xml declares Blaise)
```

See `BOOTSTRAP.txt` (also the Windows cross-build).

---

## Standard Directory Layout

```
pasbuild/
├── project.xml                  # Project config (POM equivalent)
├── src/
│   ├── main/
│   │   ├── pascal/              # All production source files (*.pas)
│   │   └── resources/           # Filtered resources (version.inc template)
│   └── test/
│       ├── pascal/              # Test source files and TestRunner.pas
│       └── resources/           # Test fixtures (copied to target/ at test-compile)
├── target/                      # Build output (generated; not in VCS)
│   ├── pasbuild                 # Compiled executable
│   ├── TestRunner               # Compiled test runner
│   ├── units/                   # Compiled units (.ppu, .o)
│   └── test-units/              # Compiled test units
├── docs/                        # AsciiDoc design and guide documents
└── samples/                     # Example projects (single, multi-module, dependency-management)
```

---

## Key Source Files

### Production Units (`src/main/pascal/`)

| File | Purpose |
|------|---------|
| `PasBuild.pas` | Program entry point — argument parsing, config loading, command dispatch |
| `PasBuild.CLI.pas` | `TArgumentParser`, `TCommandLineArgs`, goal enum `TBuildGoal`, version/date constants |
| `PasBuild.Types.pas` | Core types: `TProjectConfig`, `TBuildConfig`, `TTestConfig`, `TModuleInfo`, `TModuleRegistry`, `TProfile` |
| `PasBuild.Config.pas` | `TConfigLoader` — XML parser/validator for `project.xml`; `EProjectConfigError` exception |
| `PasBuild.Command.pas` | Abstract `TBuildCommand` base class; `TCommandExecutor` (dependency resolution, deduplication) |
| `PasBuild.Command.Reactor.pas` | `TReactorCommand` — multi-module build orchestration with Maven-style reactor summary |
| `PasBuild.ModuleDiscovery.pas` | `TModuleDiscoverer.DiscoverModules()` — walks aggregator `<modules>` list |
| `PasBuild.Dependencies.pas` | `TDependencyResolver` — resolves `<dependencies>` from the local repository, falling back to remote registries |
| `PasBuild.Settings.pas` | `TSettingsLoader` — `~/.pasbuild/settings.xml` (repositories, offline mode, HTTP timeouts) |
| `PasBuild.Remote.pas` | HTTPS client wrapper (`Net.Http.Client` + `Net.Tls.Provider`, OpenSSL), downloads, TLS verification |
| `PasBuild.Remote.Manifest.pas` | Registry version manifest (`<version>.xml`) parser |
| `PasBuild.Remote.Registry.pas` | Registry list resolution (project.xml → settings.xml → env → central) and manifest paths |
| `PasBuild.Remote.Builder.pas` | Fetch → verify SHA-256 → extract → `pasbuild compile`/`install` subprocess pipeline |
| `PasBuild.Remote.Forge.pas` | Forge detection and GitHub PR automation for `publish` |
| `PasBuild.Crypto.SHA256.pas` | Pure-Pascal SHA-256 |
| `PasBuild.Command.Publish.pas` | `TPublishCommand` — generates registry manifests, submits a PR |
| `PasBuild.ProjectFlattener.pas` | Self-contained `project.xml` for module archives (inherited version, module deps → package deps) |
| `PasBuild.Compiler.*.pas` | Compiler backends (`Backend`, `FPC`, `Blaise`, `Factory`) |
| `PasBuild.Repository.pas` | Local artifact repository support |
| `PasBuild.Utils.pas` | `TUtils` — logging (`LogInfo`/`LogError`), processes, zip, dates, console input |
| `PasBuild.Command.Clean.pas` | `TCleanCommand` |
| `PasBuild.Command.Compile.pas` | `TCompileCommand`, `TCheckCommand` (`check`: analysis only, Blaise), `TTestCompileCommand` |
| `PasBuild.Command.Test.pas` | `TTestCommand` |
| `PasBuild.Command.Package.pas` | `TPackageCommand` (ZIP archive) |
| `PasBuild.Command.Install.pas` | `TInstallCommand` (install to local repo) |
| `PasBuild.Command.Init.pas` | `TInitCommand` (scaffold new project) |

### Test Units (`src/test/pascal/`)

All test units follow the naming pattern `PasBuild.Test.*.pas` and register
`blaise.testing` test cases. `TestRunner.pas` wires them all together;
`PasBuild.Test.Files` holds shared helpers (`RemoveTreeIfExists`,
`NativePath` for expectations written with `/`, `WriteSingleEntryZip`).

---

## Architecture Patterns

### Command Pattern
- `TBuildCommand` is abstract with `Execute: Integer` and `GetDependencies`.
- `TCommandExecutor` resolves and deduplicates dependencies before executing.
- Each goal maps to a concrete command class.

### Goal Lifecycle (Maven-style)
`clean → process-resources → compile → process-test-resources → test-compile → test → package → source-package → install`

### Project Types (`TProjectType`)
- `ptApplication` — standard executable project (default)
- `ptLibrary` — library project; produces unit artifact for dependents
- `ptPom` — aggregator-only; triggers multi-module reactor build; no artifact

### Multi-Module Support
- Aggregator `project.xml` has `<packaging>pom</packaging>` and a `<modules>` list.
- `TModuleDiscoverer.DiscoverModules()` returns a `TModuleRegistry`.
- `TModuleRegistry.GetBuildOrder()` performs topological sort (DFS) with cycle detection.
- `TReactorCommand` iterates modules in build order, printing a Maven-style reactor summary.
- Module selection: `-m <name>` builds only the named module plus its dependencies.

### Version Inheritance
Child modules inherit `<version>` from the aggregator's `project.xml` when not explicitly set.

### Dependency Resolution
- `<moduleDependencies>` — inter-module deps resolved at build time via registry.
- `<dependencies>` — external deps fetched from local repository (`~/.pasbuild/repository`).

---

## project.xml Structure

```xml
<project>
  <name>MyProject</name>
  <version>1.0.0</version>          <!-- semver; child modules may omit (inherit from aggregator) -->
  <author>Name</author>
  <license>BSD-3-Clause</license>

  <packaging>pom</packaging>         <!-- omit for app; 'pom' = aggregator; 'library' = lib -->

  <modules>                          <!-- aggregator only -->
    <module>lib-core</module>
  </modules>

  <build>
    <mainSource>Main.pas</mainSource>
    <outputDirectory>target</outputDirectory>
    <executableName>myapp</executableName>
    <defines><define>UseCThreads</define></defines>
    <compilerOptions><option>-g</option></compilerOptions>
  </build>

  <test>
    <testSource>TestRunner.pas</testSource>
    <framework>fpcunit</framework>   <!-- auto | fpcunit | fptest -->
    <frameworkOptions><option>--all</option></frameworkOptions>
  </test>

  <moduleDependencies>               <!-- inter-module deps -->
    <module>lib-core</module>
  </moduleDependencies>

  <dependencies>                     <!-- external repo deps -->
    <dependency>
      <name>some-lib</name>
      <version>1.0.0</version>
    </dependency>
  </dependencies>

  <profiles>
    <profile>
      <id>release</id>
      <defines><define>RELEASE</define></defines>
      <compilerOptions><option>-O3</option></compilerOptions>
    </profile>
  </profiles>
</project>
```

---

## Development Conventions

- **TDD**: Write failing tests first, then implement until tests pass.
- **Memory**: ARC.  Break ownership cycles with `[Weak]`; `Free()` is an early release.
- **Tests**: All test classes inherit from `TTestCase` (`blaise.testing`); registered via `RegisterTest`.
- **Generics**: `TList<T>`, `TDictionary<K, V>` (`Generics.Collections`).
- **Strings**: 0-based; `Pos` returns -1 when not found; `S[I]` is a byte.
- **Windows**: paths are native (`\`); the suite passes in the Windows guest
  (plugin tests are Unix-only: their mocks are shell scripts).
- **Error handling**: Structured exceptions (`EProjectConfigError`, `EDependencyError`).
- **Test suite**: expected to pass with 0 failures. On macOS compare paths via their
  physical form (`/tmp` and `/var` are symlinks into `/private`).

---

## Known State (as of 2026-12)

- Version: 1.13.0-SNAPSHOT (v1.12.0 released 2026-12-21; v1.11.1 on 2026-11-30)
- Parallel module builds (`-T`, `<threads>`), SOURCE_DATE_EPOCH, `--color` (v1.12.0)
- Multi-module support, local dependency management and Maven-style reactor output complete
- Blaise compiler support with incremental compilation (`--unit-cache`)
- Written in Blaise since 2026-11-28 (668 tests on macOS; builds and tests itself)
- Remote dependency management implemented (design: `docs/remote-dependency-management-design.adoc`):
  registry fetch/build pipeline, `--offline`, `--force-fetch`, `settings.xml`, `publish` goal
- Central registry: https://github.com/graemeg/pasbuild-registry (first package: fpgui-framework 2.1.1)
- Forge automation: GitHub only; Codeberg/Gitea and SourceHut fall back to manual instructions
- Development branch: `master` (remotes `github` and `gitolite`)
