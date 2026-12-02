# Tests

Run these commands from the repository root in separate fresh kernels:

```sh
wolframscript -file SelfTest.wls
wolframscript -file Tests/RunTests.wls
wolframscript -file Tests/RunPublicListTests.wls
wolframscript -file Tests/RunCutGramTests.wls
wolframscript -file Tests/RunLinearPropagatorsTests.wls
wolframscript -file Tests/ListNotebooks.wls
```

The four regression runners cover the mathematical core, public List interface,
ISP mass assignment, cuts and linear propagators. They exit nonzero on a failed
or missing assertion and write ignored JSON reports in `Tests/`.
`RunTests.wls` enables the private legacy interface only for retained core tests;
the other runners test the current public interface.

`SelfTest.wls` is a short environment smoke check. `ListNotebooks.wls` evaluates
the bounded notebook cells; cells tagged `LongRunningExample` or
`ExplicitIntegralOptional` are skipped. A bounded notebook pass does not certify
every optional large search or explicit determinant.

The package has been tested with Wolfram Language 15.0 on macOS ARM64. No Wolfram
runtime is bundled. GitHub Actions runs only the dependency-free structural check:

```sh
python3 Tests/CheckRepository.py
```

That check validates packaging, local documentation links and source cleanliness;
it does not certify the symbolic calculations.
