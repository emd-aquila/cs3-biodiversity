"""Command-line entry point for checking saved testing runs."""

from .code.verify import main, verify

__all__ = ["verify"]

if __name__ == "__main__":
    main()
