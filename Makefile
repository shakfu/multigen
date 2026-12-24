BENCHMARK_RESULTS_DIR := build/benchmark_results

# Makefile for MultiGen development

.PHONY: help install test test-unit test-integration test-translation \
		test-py2c test-benchmark test-build test-memory-llvm test-c-sanitize test-c-matrix demo clean lint lint-fix format format-check typecheck \
		build docs docs-clean docs-serve docs-deploy docs-syntax capabilities unicode-tables benchmark benchmark-algorithms \
		benchmark-data-structures benchmark-report benchmark-clean qa snap \
		check check-dist publish-test publish

# Default target
help:
	@echo "MultiGen Development Commands"
	@echo "========================="
	@echo ""
	@echo "Setup:"
	@echo "  install       Install development dependencies"
	@echo "  install-dev   Install with all development extras"
	@echo ""
	@echo "Demo:"
	@echo "  demo          Compile examples/demo_c.py to C, run it and compare with CPython"
	@echo ""
	@echo "Testing:"
	@echo "  test          Run all tests with pytest"
	@echo "  test-unit     Run unit tests only"
	@echo "  test-translation  Run translation tests only"
	@echo "  test-build    Run batch build tests (includes translation)"
	@echo "  test-integration  Run integration tests only"
	@echo "  test-py2c     Run Python-to-C conversion tests"
	@echo "  test-benchmark    Run performance benchmarks"
	@echo "  test-memory-llvm  Run LLVM memory leak tests (AddressSanitizer)"
	@echo "  test-c-sanitize   Run the C differential probes under ASan and UBSan"
	@echo "  test-c-matrix     Generate C programs from crossed type tables and compare with CPython"
	@echo "  test-coverage Run tests with coverage report"
	@echo "  test-legacy   Display info about legacy unittest conversion"
	@echo ""
	@echo "Benchmarking:"
	@echo "  benchmark              Run all benchmarks across all backends"
	@echo "  benchmark-algorithms   Run algorithm benchmarks only"
	@echo "  benchmark-data-structures  Run data structure benchmarks only"
	@echo "  benchmark-report       Generate Markdown report from results"
	@echo "  benchmark-clean        Clean benchmark results"
	@echo ""
	@echo "Code Quality:"
	@echo "  lint          Run ruff linting (check only)"
	@echo "  lint-fix      Run ruff linting and apply fixes"
	@echo "  format        Format code with ruff and isort"
	@echo "  format-check  Check code formatting without changes"
	@echo "  typecheck     Run mypy type checking"
	@echo "  qa     	   Run full quality assurance checks"	
	@echo "  pre-commit    Install and run pre-commit hooks"
	@echo ""
	@echo "Build & Publish:"
	@echo "  build         Build package for distribution"
	@echo "  clean         Clean build artifacts"
	@echo "  check-dist    Verify wheel with twine check"
	@echo "  publish-test  Publish to TestPyPI"
	@echo "  publish       Publish to PyPI"
	@echo ""
	@echo "Documentation:"
	@echo "  docs          Build MkDocs documentation"
	@echo "  docs-syntax   Regenerate docs/supported_syntax.md from the feature registry"
	@echo "  capabilities  Re-measure what each backend supports"
	@echo "  unicode-tables Regenerate the C runtime's Unicode tables from this CPython"
	@echo "  check         Regenerate both and fail if either was stale (as CI does)"
	@echo "  docs-clean    Clean documentation build"
	@echo "  docs-serve    Serve documentation locally"
	@echo "  docs-deploy   Deploy documentation to GitHub Pages"

# Installation
install:
	@uv sync --reinstall-package multigen

install-dev:
	@uv run pip install -e .

# Testing
test: test-pytest

test-pytest:
	@uv run pytest tests/ -v --ignore=tests/test_demos.py --ignore=tests/translation

test-c-sanitize:
	@MULTIGEN_SANITIZE=1 uv run pytest tests/test_c_differential_probes.py -k sanitizer_clean -v

test-c-matrix:
	@uv run python scripts/c_matrix.py

test-unit:
	@uv run pytest -m "unit" tests/ -v

test-translation:
	@uv run multigen batch --continue-on-error --source-dir tests/translation

test-build:
	@uv run multigen batch --build --continue-on-error --source-dir tests/translation

test-integration:
	@uv run pytest -m "integration" tests/ -v

test-py2c:
	@uv run pytest -m "py2c" tests/ -v

test-benchmark:
	@uv run pytest -m "benchmark" tests/ -v
	@uv run python tests/benchmarks.py

test-memory-llvm:
	@echo "Running LLVM memory leak tests with AddressSanitizer..."
	@chmod +x scripts/test_llvm_memory.sh
	@./scripts/test_llvm_memory.sh

test-coverage:
	@uv run pytest --cov=src/multigen --cov-branch --cov-report=html --cov-report=term-missing --ignore=tests/test_demos.py --ignore=tests/translation tests/
	@echo ""
	@echo "Coverage report generated in htmlcov/index.html"

snap:
	@git add --all . && git commit -m 'snap' && git push

# Code quality
qa: test lint typecheck format-check

lint:
	@uv run ruff check src

lint-fix:
	@uv run ruff check --fix src

format:
	@uv run ruff format src tests
	@uv run isort --profile=black --line-length=120 src tests

format-check:
	@uv run ruff format --check src tests

typecheck:
	@uv run mypy --strict src/multigen

pre-commit:
	@pre-commit install
	@pre-commit run --all-files

# Build and distribution
build: clean
	@uv build

clean:
	@rm -rf build/
	@rm -rf dist/
	@rm -rf *.egg-info/
	@rm -rf .pytest_cache/
	@rm -rf .coverage
	@rm -rf htmlcov/
	@find . -type d -name __pycache__ -exec rm -rf {} +
	@find . -type f -name "*.pyc" -delete

# PyPI publishing
check-dist:
	@echo "Checking wheel with twine..."
	@uv run twine check dist/*

publish-test: check-dist
	@echo "Publishing to TestPyPI..."
	@uv run twine upload --repository testpypi dist/*
	@echo ""
	@echo "Package published to TestPyPI"
	@echo "Install with: pip install --index-url https://test.pypi.org/simple/ multigen"

publish: check-dist
	@echo "Publishing to PyPI..."
	@uv run twine upload dist/*
	@echo ""
	@echo "Package published to PyPI"
	@echo "Install with: pip install multigen"

# Documentation
docs-syntax:
	@uv run python scripts/generate_supported_syntax.py

capabilities:
	@uv run python scripts/generate_capability_matrix.py

# Not part of check: the tables follow this CPython's Unicode version, which CI may not share.
unicode-tables:
	@uv run python scripts/generate_c_unicode_case.py

# Mirrors the "Generated artifacts are current" CI job, scoped to the generated files.
check: docs-syntax capabilities
	@git diff --exit-code -- docs/supported_syntax.md src/multigen/frontend/backend_capabilities.json \
		|| { echo "Generated files were stale and have been regenerated; review and stage them."; exit 1; }

docs:
	@echo "Building MkDocs documentation..."
	@uv run mkdocs build
	@echo ""
	@echo "Documentation built successfully in site/"

docs-clean:
	@rm -rf site/

docs-serve:
	@uv run mkdocs serve

docs-deploy:
	@uv run mkdocs gh-deploy --force

# Feature tour of the C backend
demo:
	@mkdir -p build/demo
	@uv run multigen --build-dir build/demo build -t c examples/demo_c.py
	@build/demo/demo_c | tee build/demo/c.txt
	@uv run python examples/demo_c.py > build/demo/python.txt
	@diff build/demo/python.txt build/demo/c.txt && echo && echo "Output matches CPython."

# Development utilities
run-examples:
	@echo "Running example scripts..."
	@uv run python examples/hello_world.py
	@uv run python examples/variables.py

# CI simulation
ci-test: install-dev lint format-check typecheck test

# Performance monitoring
perf-monitor:
	@uv run python scripts/run_tests.py --category benchmark --verbose

# Package verification
verify-package: build
	@uv run python -m twine check dist/*
	@uv run pip install dist/*.whl
	@uv run python -c "import multigen; print(f'MultiGen version: {multigen.__version__}')"

# Development server (for future web interface)
dev-server:
	@echo "Development server not yet implemented"
	@echo "Planned: Web interface for code generation and testing"

# Benchmarking
benchmark:
	@echo "Running all benchmarks across all backends..."
	@mkdir -p $(BENCHMARK_RESULTS_DIR)
	@uv run python scripts/benchmark.py --category all --output $(BENCHMARK_RESULTS_DIR)
	@echo ""
	@echo "Generating report..."
	@uv run python scripts/generate_benchmark_report.py $(BENCHMARK_RESULTS_DIR)/benchmark_results.json --output $(BENCHMARK_RESULTS_DIR)/benchmark_report.md
	@echo ""
	@echo "Results saved to: $(BENCHMARK_RESULTS_DIR)/"
	@echo "View report: $(BENCHMARK_RESULTS_DIR)/benchmark_report.md"

benchmark-algorithms:
	@echo "Running algorithm benchmarks..."
	@uv run python scripts/benchmark.py --category algorithms --output $(BENCHMARK_RESULTS_DIR)
	@uv run python scripts/generate_benchmark_report.py $(BENCHMARK_RESULTS_DIR)/benchmark_results.json --output $(BENCHMARK_RESULTS_DIR)/benchmark_report.md

benchmark-data-structures:
	@echo "Running data structure benchmarks..."
	@uv run python scripts/benchmark.py --category data_structures --output $(BENCHMARK_RESULTS_DIR)
	@uv run python scripts/generate_benchmark_report.py $(BENCHMARK_RESULTS_DIR)/benchmark_results.json --output $(BENCHMARK_RESULTS_DIR)/benchmark_report.md

benchmark-report:
	@echo "Generating benchmark report..."
	@uv run python scripts/generate_benchmark_report.py $(BENCHMARK_RESULTS_DIR)/benchmark_results.json --output $(BENCHMARK_RESULTS_DIR)/benchmark_report.md
	@echo "Report saved to: $(BENCHMARK_RESULTS_DIR)/benchmark_report.md"

benchmark-clean:
	@echo "Cleaning benchmark results..."
	@rm -rf $(BENCHMARK_RESULTS_DIR)
	@echo "Benchmark results cleaned"
