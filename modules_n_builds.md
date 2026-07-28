# OCaml & Dune Complete Guide

## Module System

### Executables - You MUST List Modules
```lisp
(executable
 (name hello)
 (modules hello my_module))
```

When building an executable, you **must explicitly list** all `.ml` files used.

### Libraries - Auto-Discovery
```lisp
(library
 (name my_library))
```

For libraries, Dune **auto-discovers all `.ml` files** in the directory. You don't need to list them (but you can if you want to exclude some).

---

## Nested Modules (Inside Files)

### When to Use Nested Modules
Define nested modules when you want to **group related code in one file** or **hide implementation details**:

```ocaml
(* components.ml *)
module Health = struct
  type t = { hp: int }
  let create hp = { hp }
  let take_damage t damage = { hp = t.hp - damage }
end

module Position = struct
  type t = { x: int; y: int }
  let create x y = { x; y }
  let move t dx dy = { x = t.x + dx; y = t.y + dy }
end
```

Access: `My_library.Components.Health.create`

### When NOT to Use Nested Modules
Don't create nested modules just to organize a single file. This creates unnecessary nesting:

```ocaml
(* BAD - unnecessary nesting *)
module Special_Module = struct
  let x = 10
end
```

---

## Project Structure

### Typical Layout
```
my_game/
├── dune-project           ← Project metadata (required)
├── bin/
│   ├── dune               ← Executable definition
│   └── main.ml
├── libs/
│   ├── my_library/
│   │   ├── dune           ← Library definition
│   │   ├── components.ml
│   │   └── systems.ml
│   └── data_structures/
│       ├── dune           ← Another library
│       ├── tree.ml
│       └── graph.ml
└── assets/
    ├── sprites/
    ├── sounds/
    └── maps/
```

### Key Points
- **Every directory with code needs its own `dune` file**
- **`dune-project` goes at the root** (only one, project metadata)
- Use `bin/` for executables (convention, not required)
- Use `libs/` for libraries (convention, not required)

---

## Dune Files

### `dune-project` (Root)
```lisp
(lang dune 3.0)
(name my_game)
```

This is **project metadata only**. One per project.

### `bin/dune` (Executable)
```lisp
(executable
 (name main)
 (libraries my_library data_structures))
```

- `(name main)` → Creates `main.exe`
- `(libraries ...)` → Lists dependencies on other libraries

### `libs/my_library/dune` (Library)
```lisp
(library
 (name my_library))
```

Auto-discovers all `.ml` files in the directory.

---

## Building

### Debug Build (Development)
```bash
dune build                      # Build everything
dune build bin/main.exe         # Build specific executable
dune exec bin/main.exe          # Build and run
```

Output: `_build/default/bin/main.exe`

### Release Build (Optimized)
```bash
dune build --profile release bin/main.exe
```

- Compiler optimizations enabled
- Better performance
- Smaller file size

Output: `_build/default/bin/main.exe` (same location, optimized)

---

## Build Artifacts (The `_build` Directory)

Dune creates **temporary build artifacts** in `_build/default/`:
- `.eobjs/` → Compiled object files
- `.cma`, `.cmxa` → Compiled libraries
- `.merlin` → IDE support
- `.ml-gen` → Generated files
- `.db` → Build metadata

### What to Do with Artifacts
- ✅ **Ignore them** — They're auto-generated
- ✅ **Add `_build/` to `.gitignore`** — Don't commit them
- ✅ **They regenerate on `dune build`** — No need to clean up manually

**You only care about the final executable.**

---

## Shipping Your Game (Single Executable)

### The Distribution Format
```
my_game_release/
├── game.exe              ← Single executable (everything included!)
├── assets/
│   ├── sprites/
│   │   ├── player.png
│   │   ├── enemy.png
│   │   └── ...
│   ├── sounds/
│   │   ├── jump.wav
│   │   └── ...
│   └── config.json
└── README.txt
```

### How to Package
```bash
# Build release version
dune build --profile release bin/game.exe

# Create distribution folder
mkdir -p my_game_release/assets

# Copy executable
cp _build/default/bin/game.exe my_game_release/

# Copy assets
cp -r assets/* my_game_release/assets/

# Create zip
zip -r my_game_release.zip my_game_release/
```

### Why This is Awesome
- ✅ **Single executable** — Everything compiled in, no runtime needed
- ✅ **No dependencies** — Users just run `game.exe`, no setup
- ✅ **Clean distribution** — Code + assets, nothing else
- ✅ **Like Go, C, C++** — Compiled languages do this naturally
- ❌ **Unlike Python, Node.js, Java** — No runtime, no package managers

---

## Cross-Platform Building

### Option 1: Build Natively on Each Platform (Simplest)
```bash
# On Windows
dune build --profile release bin/game.exe

# On Mac  
dune build --profile release bin/game.exe

# On Linux
dune build --profile release bin/game.exe
```

Each machine produces an executable for that OS.

### Option 2: Use CI/CD (Recommended)
Set up **GitHub Actions** to automatically build on all platforms:

```yaml
# .github/workflows/build.yml
name: Build Game
on: [push]

jobs:
  build:
    runs-on: ${{ matrix.os }}
    strategy:
      matrix:
        os: [ubuntu-latest, macos-latest, windows-latest]
    steps:
      - uses: actions/checkout@v2
      - uses: ocaml/setup-ocaml@v2
      - run: dune build --profile release bin/game.exe
      - run: |
          mkdir -p release/game
          cp _build/default/bin/game.exe release/game/
          cp -r assets release/game/
      - uses: actions/upload-artifact@v2
        with:
          name: game-${{ matrix.os }}
          path: release/
```

**Benefits:**
- ✅ Automatic builds on every push
- ✅ Builds simultaneously on Windows, Mac, Linux
- ✅ Download ready-made executables for each OS
- ✅ Most indie game devs use this approach

### Option 3: Cross-Compilation (Advanced)
Build for other platforms from one machine. **Not recommended** — very complex setup.

---

## Summary: The Workflow

### Development
```bash
# 1. Write code in src files
# 2. Create/edit dune files
# 3. Build and test
dune exec bin/game.exe

# 4. Repeat
```

### Release
```bash
# 1. Build optimized version
dune build --profile release bin/game.exe

# 2. Package with assets
mkdir release/game
cp _build/default/bin/game.exe release/game/
cp -r assets release/game/

# 3. Distribute (single executable + assets)
zip -r game.zip release/game/
```

### Key Takeaway
**OCaml produces a single, self-contained executable.** No runtime dependencies, no package managers, no setup. Just run the `.exe`. This is a massive advantage for game distribution compared to interpreted languages.

---

## Common Issues

### "No config found for file X.ml. Try calling 'dune build'."
**Problem:** Missing `dune` file in the directory  
**Solution:** Create a `dune` file with appropriate stanza (library or executable)

### Module name repeated twice (e.g., `Components.Component.x`)
**Problem:** Unnecessary nested module  
**Solution:** Remove the nested module wrapper; the file name already creates a module

### Build fails, artifacts still in `_build/`
**Problem:** Stale build artifacts  
**Solution:** Run `dune clean`, then `dune build` (Dune usually handles this automatically)

---

## Tips

1. **One `dune-project` per project** (at root)
2. **One `dune` file per directory** with code
3. **Executables must list modules**, libraries auto-discover
4. **Use nested modules for organization**, not every file
5. **`_build/` is temporary** — ignore it, add to `.gitignore`
6. **Only ship the `.exe`** (and assets) — nothing else needed
7. **Use GitHub Actions** for cross-platform builds
8. **--profile release** for optimized builds

---

Happy coding! 🎮
