(add-to-list 'load-path (file-truename "../"))
(add-to-list 'load-path (file-truename "."))
(require 'garnett)
(require 'test-garnett)

(setq garnett-project-root-directory  (file-truename "..")
      garnett-static-dir              ".")

(ert-run-tests-batch-and-exit "garnett-test")

