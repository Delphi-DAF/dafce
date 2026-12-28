# BDS turbo

Builds all the C++Builder projects of a repository fast. It changes neither the `.cbproj` files nor what
the IDE does: it is another way to build the same sources.

```bat
BDS turbo                      :: whatever has changed
BDS turbo --path:mylib         :: a single project, with the ones it uses already built
BDS turbo --rebuild            :: everything from scratch
BDS turbo --config:Release     :: Release
BDS turbo --list               :: which projects there are and their link order, without building
```

A **project** is a `.cbproj`, and it produces a DLL, a package or an executable. `--path:` takes its name,
as `--list` shows it, or the path of the `.cbproj`.

**It only works for C++Builder and Win64x**, and there is no need to ask for it: it takes neither
`--platform:` nor `--64`. The Win32 and classic Win64 compilers lack what it requires. A repository with
Delphi projects only has nothing to do: `BDS make` and `BDS build` stay the same.

## Using it in a repository

1. Copy `BDS.bat`, `bds.turbo.targets`, `bds.turbo.project.targets` and this guide to the root of the
   repository. They always go together and are not edited.
2. Run `BDS turbo --init`. It creates two files that do belong to that repository, and go into version
   control:
   - **`<folder>.turbo.proj`**: what to build. It lists every `.groupproj`; with `--path:`, only the one
     you name. Delete the ones you do not want.
   - **`turboPCH.h`**: the shared precompiled header. It is a **draft** and has to be reviewed.
3. Run `BDS turbo`. If it fails, look for the line that starts with `FIX:`; it says what to change and where.
4. Compare the result with that of the normal build: each DLL exports the same, and the application passes
   its tests.

There is no need to write the list of projects or their order. On every build, turbo reads the `.groupproj`
files and works out which libraries each project links. A new project is included as soon as it is added to
its group in the IDE.

### Reviewing `turboPCH.h`

- If the projects already shared a precompiled header, the draft starts from it.
- The rest are the third-party headers that at least a quarter of the projects use.
- **Do not add headers of your own that depend on macros of each project**, such as those for exporting or
  importing.
- If a header needs another one before it, change the order.
- If a name becomes ambiguous, there is one header too many: remove those that fewer projects use.

## How it works

| What it does | Why it saves time |
|---|---|
| A single precompiled header for all the projects | The VCL and the components are processed once, and not once per project |
| Compiles several `.cpp` files together | Your own headers are read once per group of files, and not once per file |
| Compiles all the projects at once and then links them in order | Compiling a project does not need the others; linking it does |

**Compiling several sources together is a known technique**: it is called a *unity build* or *jumbo build*.
CMake, Meson, Visual Studio and Unreal Engine have it. To learn more:

- [Unity build](https://en.wikipedia.org/wiki/Unity_build), on Wikipedia: what it is, pros and cons.
- [Unity builds](https://mesonbuild.com/Unity-builds.html), from Meson: the shortest explanation.
- [`UNITY_BUILD`](https://cmake.org/cmake/help/latest/prop_tgt/UNITY_BUILD.html), from CMake: which sources
  clash when put together and how to avoid it.
- [Support for Unity (Jumbo) Files](https://devblogs.microsoft.com/cppblog/support-for-unity-jumbo-files-in-visual-studio-2017-15-8-experimental/),
  from the Visual C++ team: how they built it into Visual Studio.
- [Precompiled Headers](https://clang.llvm.org/docs/UsersManual.html#precompiled-headers), from Clang, the
  Win64x compiler: how the other half works.

## When it fails

| What happens | What to do |
|---|---|
| `redefinition of…` or `… is ambiguous` in a `.cpp` that compiles with `BDS make` | It clashes with another source compiled together with it: add it to `TurboSeparate` |
| `Could not locate the file '….o'` when linking | The precompiled header brings a unit whose package that project does not link: add to `TurboPackages` the `.bpi` the message names |
| `could not open 'x.lib'`, and `x` is one of the projects | Turbo missed that dependency, for instance because the `#pragma` is in a header: declare it in the dependencies of the group, in the IDE |
| `Some projects link in a circle` | Two projects declare each other: there is a `#pragma link` or a library in a `.cbproj` too many |
| A project of the group is not a C++Builder one | Declare it in `TurboExclude` and build it first with `BDS make` |

`TurboSeparate` and `TurboPackages` go in the `.turbo.proj` file, with the values separated by `;`:

```xml
<PropertyGroup>
  <TurboPCH>$(PRJ_DIR)\turboPCH.h</TurboPCH>
  <TurboPackages>bindengine.bpi;bindcomp.bpi</TurboPackages>
  <TurboSeparate>odd.cpp;other.cpp</TurboSeparate>
</PropertyGroup>
```

The full list of what it takes is at the top of `bds.turbo.targets`.

## Worth knowing

- **It rebuilds what is needed** when a `.cpp`, one of your headers or a `.dfm` changes. After updating
  third-party components, use `--rebuild`.
- **Objects go apart**, to `out\<Platform>\turbo\<Config>\<project>`. Binaries go where each `.cbproj` says.
  With `PRJ_OUT_LAYOUT=platform`, Release goes to `out\Release`, so that it does not overwrite Debug.
- **It can hide a missing `#include`**, because another source compiled together brings it. The binary is not
  affected, but the normal build or the IDE will fail: run the normal build from time to time.
- **Before using it for a release**, run the tests on what turbo built. When sources are put together, a macro
  or a `using` in one of them reaches the next. That usually gives an error, but it is not certain.
- **Static libraries are untested.** DLLs, packages and executables are tested.
