# Contributing

For questions and reproducible problems, open a
[GitHub issue](https://github.com/YuhangJia-Jyh/BaikovForge/issues).
Include the package version, Wolfram Language version (`$Version`), operating
system, complete input and any messages. Small examples are especially helpful.

For a code change, open a pull request describing the affected behavior and its
validation. Add a regression for a mathematical or interface fix. Preserve exact
symbolic arithmetic, physical propagator indices, masses and denominator signs.
Keep `QuickStart.nb` and `Usage.nb` consistent with public behavior.

The package is self-contained: `BaikovForge.wl` loads its bundled `Kernel/`
sources. See [Tests/README.md](Tests/README.md) for the test commands. GitHub
Actions checks repository structure; Wolfram regressions require a separately
installed, licensed Wolfram runtime and are run locally.

Contributions are submitted under the repository's [MIT license](LICENSE).
