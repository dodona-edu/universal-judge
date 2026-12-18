"""
This package contains all things related to supporting programming languages. This
ranges from the templates for actually generating the code, to the actual code
needed to execute the templates.

In short, if it has to do with the templates or is programming language specific,
you will probably find it in this package.
"""

import importlib
from typing import TYPE_CHECKING

from tested.languages.language import Language

if TYPE_CHECKING:
    from tested.configs import GlobalConfig

# The class of each language, in tested.languages.<language>.config. A run only needs one of
# them, so they are imported on request.
LANGUAGES = {
    "bash": "Bash",
    "c": "C",
    "haskell": "Haskell",
    "java": "Java",
    "javascript": "JavaScript",
    "typescript": "TypeScript",
    "kotlin": "Kotlin",
    "python": "Python",
    "csharp": "CSharp",
    "cpp": "CPP",
}


def language_class(language: str) -> type[Language]:
    module = importlib.import_module(f"tested.languages.{language}.config")
    return getattr(module, LANGUAGES[language])


def get_language(global_config: GlobalConfig | None, language: str) -> Language:
    """
    Get the configuration for a programming language.
    """
    return language_class(language)(global_config)


def language_exists(language: str) -> bool:
    return language in LANGUAGES
