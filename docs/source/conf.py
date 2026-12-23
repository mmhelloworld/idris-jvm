# Configuration file for the Sphinx documentation builder.
#
# For the full list of built-in configuration values, see the documentation:
# https://www.sphinx-doc.org/en/master/usage/configuration.html

# -- Project information -----------------------------------------------------
# https://www.sphinx-doc.org/en/master/usage/configuration.html#project-information

project = 'Idris JVM'
copyright = '2024, Marimuthu Madasamy'
author = 'Marimuthu Madasamy'

# -- General configuration ---------------------------------------------------
# https://www.sphinx-doc.org/en/master/usage/configuration.html#general-configuration

extensions = []

templates_path = ['_templates']
exclude_patterns = ['_build', 'Thumbs.db', '.DS_Store']

# -- Options for HTML output -------------------------------------------------
# https://www.sphinx-doc.org/en/master/usage/configuration.html#options-for-html-output

html_theme = "sphinx_rtd_theme"
# The sidebar has every page's sections, not only those of the current page,
# and navigation.css keeps the first level of them open
html_theme_options = {'navigation_depth': 5, 'display_version': True, 'collapse_navigation': False}
html_static_path = ['_static']
html_css_files = ['navigation.css']
