#!tuna
(import (icons) (tables))

(icons:define-set material
  (folder "material-icons/vscode-material-icon-theme/icons")
  (light "_light")
  (aliases
    (folder folder-base)
    (git-commit git) (git-rebase git) (ignore git) (spring-boot-properties-yaml yaml) (ansible yaml)
    (ansible-jinja yaml) (xquery xml) (xsl xml) (ini settings) (properties settings)
    (spring-boot-properties settings) (jsonl json) (jsonc json) (json5 json) (aspnetcorerazor razor)
    (ets typescript) (perl6 perl) (hxml haxe) (robotframework robot) (scss sass) (testOutput visualstudio)
    (vb visualstudio) (ng-template angular) (nimble nim) (lang-cfml coldfusion) (javascriptreact react)
    (django-html django) (django-txt django) (gdscript godot) (gdresource godot-assets)
    (gdshader godot-assets) (viml vim) (reason_lisp reason) (bibtex bibliography) (apex salesforce)
    (dockerfile docker) (dockercompose docker) (dockerbake docker) (csv table) (tsv table) (psv table)
    (bat console) (awk console) (shellscript console) (coffeescript coffee) (pip-requirements python-misc)
    (vue-postcss vue) (vue-html vue) (plaintext document) (jade pug) (rsweave r) (sql database) (kql kusto)
    (ssh_config lock) (typescriptreact react_ts) (search-result search) (mcfunction minecraft) (twee3 twine)
    (twee3-harlowe-3 twine) (twee3-chapbook-1 twine) (twee3-sugarcube-2 twine) (pgn chess)
    (text-gemini gemini) (v vlang) (wolfram wolframlanguage) (shaderlab shader) (hlsl shader) (glsl shader)
    (wgsl shader) (capnb cds) (cds-markdown-injection cds) (concourse-pipeline-yaml concourse)
    (concourse-task-yaml concourse) (systemd-conf systemd) (systemd-unit-file systemd)))

(tables:set! icons:ranks material 40)
