---
description: "Python coding conventions for this project"
applyTo: "**/*.py"
---
# Python Coding Guidelines

## General

- Use type hints for all function signatures, including tests.
- Follow PEP 8 formatting.
- Keep line length to 88 characters or less.
- Prefer f-strings over `.format()` or `%`.
- Use `pathlib` instead of `os.path`.
- Do not import `annotations` from `__future__` unless you explicitly need it for forward references.

## Docstrings

- Always write docstrings for public functions and classes.
- For public functions and classes always include a single line description and the parameters and return types. If the function is complex, include a more detailed description after the first line description.
- Use triple double quotes `"""` for docstrings.
- For private functions and classes, still implement single line docstrings.
- Keep docstrings within the 88 character line length limit.
- Use the google style guide for docstirngs. See [Google Python Style Guide](https://google.github.io/styleguide/pyguide.html#38-comments-and-docstrings) for more information.

## Tests

- Use `pytest` for writing tests.
- Place tests in a `tests` directory.
- The top-level structure in the `tests` directory is `unit`, `component`, `performance`, `integration` and `end_to_end` subdirectories. Each subdirectory contains tests for the corresponding type of test.
- Within each subdirectory, the tests are organized into modules that mirror the structure of the source code. The slight caveat to this is that the `ladybird_umbrella` folder should be excluded as this directory contains all code. For example, if the source code has a module `src/foo/bar.py`, the corresponding unit test module would be `tests/unit/test_bar.py`.
- Within a test script, organise tests into classes for related functionality or tests of a single function. Each class should be named `Test<Functionality>` or `Test<FunctionName>`.
- Use `conftest.py` files to define fixtures providing setup and data for tests. Fixtures should be defined at the highest level possible to avoid duplication and to make them available to all tests that need them. For fixtures that are only used in a single test module, define them in that module. Using session scoped fixtures for shared resources that have significant setup time, but are not modified by tests. 
- Be careful to avoid modifying shared resources that are not function scoped in tests, particularly DataFrames providing data.
- Be careful to avoid using fixtures that are too broad in scope, as they can make tests harder to understand and maintain. Use fixtures that are specific to the test being run, and avoid using fixtures that are not needed for a particular test.
- When using `pytest.raises` to test for exceptions, use the `match` argument to check for specific error messages. This helps ensure that the correct exception is being raised and that the error message is informative.
- Additionally, when using `pytest.raises` ensure that the specific line that is expected to raise the exception is wrapped in the `with` statement. This helps ensure that the correct line of code is being tested and that the test is not passing due to an exception being raised in a different part of the code.
