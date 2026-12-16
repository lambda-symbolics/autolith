(in-package #:autolith)

;;;; -- Terminal Settings --

(defclass terminal-choice-setting (client-setting choice-setting)
  ()
  (:documentation "A choice setting that only the terminal client reads."))

(defclass terminal-boolean-setting (client-setting boolean-setting)
  ()
  (:documentation "A boolean setting that only the terminal client reads."))

(define-setting :terminal-theme (terminal-choice-setting)
  :label                        "Theme"
  :group                        :terminal
  :documentation                "The presentation theme: autolith, or almighty for yellow on blue."
  :scope                        :durable
  :type                         '(member :autolith :almighty)
  :options                      '(:autolith :almighty)
  :default                      ':autolith)

(define-setting :keybinds (client-setting)
  :label                  "Terminal keybindings"
  :group                  :terminal
  :documentation          "Terminal actions mapped to (keys . description) entries."
  :scope                  :session
  :visible-p              nil
  :type                   'hash-table
  :default                (lambda (configuration)
                            (declare (ignore configuration))
                            (alexandria:copy-hash-table *terminal-keybinds-default*))
  :validator              'terminal-keybinds--configuration-problem)

(define-setting :boot-screen-linger-p (terminal-boolean-setting)
  :label                              "Boot screen waits for Space"
  :group                              :terminal
  :documentation                      "Whether startup waits for Space or Enter once ready."
  :scope                              :durable
  :environment                        "AUTOLITH_BOOT_LINGER"
  :default                            t)
