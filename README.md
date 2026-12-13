# oxmolu

Haskell linter and formatter.

```bash
cargo install --path .

oxmolu check src/        # lint + format check
oxmolu check --fix src/  # fix and format in place
oxmolu fmt --diff src/
oxmolu init              # write .oxmolu.toml
```

Fixes are not type-aware, so review the diff.
