# Unreleased

- Use build-type `Simple` instead of `Custom`. The package no longer limits the
  version of the Cabal library, and Cabal no longer rebuilds the guide but
  installs the pre-built one. The man page is only installed by `make install`.
- Stop distributing polytable.sty and lazylist.sty. Both are available from
  CTAN and part of TeX Live.
- The environment variable `lhs2tex_datadir` overrides the directory in which
  lhs2TeX looks for its library files.

# lhs2tex-1.26 (2025-12-30)

- Support for up to ghc-9.14.1 and cabal-3.14
  (thanks to Naïm Camille Favier and Sebastian Graf).
- Replace amsmath with newtxmath
  (thanks to Sebastian Graf).

# lhs2tex-1.25 (2023-11-14)

- Support for up to ghc-9.8.1.
- Drop support for ghc versions older than 8.2.
- Update bundled version of polytable.sty to 0.8.6.
- Working GitHub CI.
- Better error messages for --pre.
- Add some missing keywords for Agda.

# lhs2tex-1.24 (2020-05-01)

- Fix line number calculation for LINE pragmas (#81).
- Fix filepaths in preprocessor mode (#80).

# lhs2tex-1.23 (2020-02-25)

- Compatibility with ghc-8.8 and Cabal-3.0 (#76).
- Lexing of hexadecimal and octal literals (#74).

# lhs2tex-1.22 (2018-09-23)

- Compatibility with ghc-8.6.

# lhs2tex-1.21 (2018-09-10)

- Some code refactoring.
- Experimental markdown mode.
- Improved output when using deprecated modes (#59).
- Compatibility with ghc-8.4 (#69).
- Fix in the formatting directives parser (#64).

