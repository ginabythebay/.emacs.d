;;; package --- Summary --- Gina Whites Emacs initialization for home laptop

;;; Commentary:
;;; Stuff here

;;; Code:

(require 'gina-launcher)
(customize-set-variable
 'gina-default-buffers
 '((shells  "/sys" "/scratch" "/scan" "/music" "/pinky-src" "/pinky" "/boltbarn" "/blog")
   (files
    "~/Source/278"
    "~/Source/DOER/snippets/snippets.org"
    "~/finances/inbox"
    "~/.emacs.d/init.el"
    "~/.emacs.d/hosts/init-octavia.el")))

;; from https://emacs.stackexchange.com/a/21851
;; Turn `C-]' into a sticky "super" modifier.
(define-key local-function-key-map [?\C-\]] 'event-apply-super-modifier)
;; Move the global binding for C-] to C-s-]
(define-key global-map [?\C-\s-\]] (lookup-key global-map [?\C-\]] t))
(define-key global-map [?\C-\]] nil)


(global-text-scale-adjust 4)

(provide 'init-Airabella.local)
;;; init-Airabella.local.el ends here
