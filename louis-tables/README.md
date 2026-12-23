# louis-tables

The braille tables of [liblouis](https://liblouis.io), compressed and built into the
binary, for [louis-rs](https://crates.io/crates/louis-rs).

Don't depend on this crate directly. Turn on the `tables` feature of louis-rs instead, and
load the tables through `louis::BundledTables`:

```toml
louis-rs = { version = "0.5", features = ["tables"] }
```

This crate has no API of its own to rely on: it changes with louis-rs, without regard to
semantic versioning.

The files in `tables/` are a copy made by `copy-tables-from-liblouis.sh`. Report and fix problems with a table in
[liblouis](https://github.com/liblouis/liblouis).

## License

Most tables are LGPL-2.1-or-later, ten are LGPL-3.0-or-later. A table states its licence at
the top; those that state none are under the licence of liblouis, LGPL-2.1-or-later.

`LICENSE-GPL-3.0` is included because the LGPL-3.0 builds on its text; no table is under the
GPL itself.
