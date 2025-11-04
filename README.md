# rt-vibe

A ray tracer implemented purely by vibe coding.

## Getting Started

This project uses Nix flakes for development environment management.

### Prerequisites

- Nix with flakes enabled
- direnv (optional but recommended)

### Setup

1. Allow direnv (if using):
   ```bash
   direnv allow
   ```

2. Or manually enter the nix shell:
   ```bash
   nix develop
   ```

### Building

```bash
cabal build
```

### Running

```bash
cabal run rt-vibe
```

### Development

```bash
# Start GHCi REPL
cabal repl

# Auto-rebuild on changes
ghcid

# Run tests
cabal test

# Format code
ormolu --mode inplace $(find . -name '*.hs')

# Lint code
hlint .
```

## Project Structure

```
rt-vibe/
├── src/          # Library code
├── app/          # Executable
├── test/         # Tests
└── flake.nix     # Nix development environment
```
