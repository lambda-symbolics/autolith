(:package                    "autolith"
 :package-definition         "src/core/package.lisp"
 :package-directories        ("src/" "client/" "tests/" "release/" "lodes/")
 :typed-directories          ("src/" "client/" "tests/" "release/" "lodes/")
 :mallet-project-directories ("src/" "client/" "release/" "lodes/")
 :system-definitions         ("autolith.asd"
                              "lodes/debug/autolith-debug.asd"
                              "lodes/lsp/autolith-lsp.asd"
                              "lodes/structural/autolith-structural.asd"
                              "lodes/systemone/autolith-systemone.asd"
                              "lodes/emacs/autolith-emacs.asd"))
