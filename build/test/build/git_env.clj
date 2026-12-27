(ns build.git-env
  "The environment for processes of tests that use a temporary repository."
  (:require
   [babashka.process :as process]
   [clojure.string :as str]))

(defn isolated-env
  "Return the environment of this process, without the variables that connect
  git to one repository.
  Git sets them for a command that it starts, for example in a rebase.  With
  them, a test would write to that repository and not to its temporary one."
  []
  (apply dissoc
         (into {} (System/getenv))
         (str/split-lines
          (:out (process/shell {:out :string}
                               "git" "rev-parse" "--local-env-vars")))))
