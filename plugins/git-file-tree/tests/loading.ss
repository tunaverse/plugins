(import (tuna) (test) (file-tree-test) (git-file-tree-test) (git-test repositories))

;; Not imported here, so that the tree is there before it is loaded.

(git-file-tree-test:repository! "r" "a.txt")
(git-test/repositories:write-file! "r/a.txt" "changed\n")

(file-tree-test:plant! "Loading" '("~/r") '("~/r" "~/r/a.txt"))

(test "loading the plugin with a tree shown colours it"
  (git-file-tree-test:wait-lettered '("r" "a.txt"))
  (load-module! '(git-file-tree))
  (git-file-tree-test:wait-lettered '("r M" "a.txt M")))

