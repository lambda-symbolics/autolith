(:package                    "autolith"
 :package-definition         "src/core/package.lisp"
 :package-directories        ("src/" "client/" "tests/" "release/" "lodes/" "extras/")
 :typed-directories          ("src/" "client/" "tests/" "release/" "lodes/" "extras/")
 :mallet-project-directories ("src/" "client/" "release/" "lodes/" "extras/")
 :system-definitions         ("autolith.asd"
                              "extras/cli-providers/autolith-antigravity.asd"
                              "extras/cli-providers/autolith-claude-code.asd"
                              "extras/cli-providers/autolith-cli-provider.asd"
                              "lodes/debug/autolith-debug.asd"
                              "lodes/lsp/autolith-lsp.asd"
                              "lodes/structural/autolith-structural.asd"
                              "lodes/systemone/autolith-systemone.asd"
                              "lodes/emacs/autolith-emacs.asd"))
