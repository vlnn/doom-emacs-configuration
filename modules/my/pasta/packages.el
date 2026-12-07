;; -*- no-byte-compile: t; -*-
(when (file-directory-p "~/src/pasta-system")
  (package! pasta :recipe (:local-repo "~/src/pasta-system" :files ("*.el"))))
