# mise
[mise](https://mise.jdx.dev) manages dev tool versions. This package holds the
global config, symlinked to `~/.config/mise/config.toml`.

## Setup
```sh
just mise::stow
mise ls        # should now list github:steveyegge/beads … (missing)
mise install   # downloads bd
```

Shell activation (`eval "$(mise activate zsh)"`) lives in `.zshrc`.

## Tools
- beads (`bd`), installed from GitHub releases via `github:steveyegge/beads`
- OpenSpec (`openspec`), installed from npm via `npm:@fission-ai/openspec`
