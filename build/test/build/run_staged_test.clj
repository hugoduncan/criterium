(ns build.run-staged-test
  (:require
   [babashka.fs :as fs]
   [babashka.process :as process]
   [build.git-env :as git-env]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

;; The tests run the real program in temporary git repositories.  The command
;; on the staged tree is a shell command, so they need git and a POSIX shell
;; only.

(def ^:private program (str (fs/absolutize "scripts/run-staged.sh")))

(defn- write-file! [dir path content]
  (let [file (fs/path dir path)]
    (fs/create-dirs (fs/parent file))
    (spit (fs/file file) content)))

(defn- git! [{:keys [repo env]} & args]
  (apply process/shell {:dir repo :env env :out :string} "git" args))

(defn- with-project
  "Call f with a project: a temporary git :repo with one commit, a :hooks
  directory, a :bin directory for commands, a :tmp directory for the temporary
  files of the program, and the :env of each process."
  [f]
  (fs/with-temp-dir [dir {}]
    (let [path #(str (fs/path dir %))
          dirs {:repo (path "repo")
                :hooks (path "hooks")
                :bin (path "bin")
                :tmp (path "tmp")}
          project (assoc dirs :env (git-env/isolated-env))]
      (run! fs/create-dirs (vals dirs))
      (git! project "init" "--quiet")
      ;; The configuration of the user must not change the result.
      (doseq [[k v] {"user.name" "Test"
                     "user.email" "test@example.com"
                     "commit.gpgsign" "false"
                     "core.autocrlf" "false"
                     "core.hooksPath" (:hooks project)
                     ;; A commit starts maintenance in the background, which
                     ;; can change files while the test deletes them.
                     "maintenance.auto" "false"}]
        (git! project "config" k v))
      (write-file! (:repo project) "a.txt" "first\n")
      (git! project "add" "a.txt")
      (git! project "commit" "--quiet" "-m" "first")
      (f project))))

(defn- run-staged
  "Run the program with args in the repository, and return its result.
  The program also gets the variables in extra-env."
  [{:keys [repo tmp env]} extra-env & args]
  (apply process/sh {:dir repo
                     :env env
                     :extra-env (assoc extra-env "TMPDIR" tmp)}
         program args))

(defn- failing-git
  "Put a git command in :bin that fails for subcommand, and starts the real git
  for each other one.  Return the variables that make a process use it."
  [{:keys [bin env]} subcommand]
  (let [git (fs/path bin "git")]
    (spit (fs/file git)
          (str "#!/bin/sh\n"
               "[ \"$1\" = " subcommand " ] && exit 1\n"
               "exec '" (fs/which "git") "' \"$@\"\n"))
    (fs/set-posix-file-permissions git "rwxr-xr-x")
    {"PATH" (str bin fs/path-separator (get env "PATH"))}))

(defn- commit
  "Commit with args, and a pre-commit hook that runs script on the staged tree.
  Return the :exit status, and the output of the hook as :out."
  [{:keys [repo hooks tmp env]} script & args]
  (let [hook (fs/path hooks "pre-commit")]
    (spit (fs/file hook)
          (str "#!/bin/sh\nexec '" program "' sh -c '" script "'\n"))
    (fs/set-posix-file-permissions hook "rwxr-xr-x")
    (apply process/sh {:dir repo
                       :err :out
                       :env env
                       :extra-env {"TMPDIR" tmp}}
           "git" "commit" "--quiet" "-m" "next" args)))

(defn- file-contents
  "Return a map from each file below dir, also in .git, to its bytes."
  [dir]
  (into {}
        (comp (filter fs/regular-file?)
              (map (juxt str (comp vec fs/read-all-bytes))))
        (fs/glob dir "**" {:hidden true})))

(deftest staged-tree-test
  ;; The command must see the content and the file list of the next commit.
  (testing "the staged run"
    (testing "gives the staged content, not the content of the work tree"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "a.txt" "staged\n")
          (git! project "add" "a.txt")
          (write-file! repo "a.txt" "unstaged\n")
          (is (= "staged\n"
                 (:out (run-staged project {} "cat" "a.txt")))))))
    (testing "tracks each staged file, and has no other file"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo ".gitignore" "*.log\n")
          (write-file! repo "d/é b.txt" "")
          (write-file! repo "tracked.log" "")
          (git! project "add" "--force" ".")
          (write-file! repo "untracked.txt" "")
          (write-file! repo "ignored.log" "")
          (let [files "./.gitignore\n./a.txt\n./d/é b.txt\n./tracked.log\n"]
            (is (= files
                   (:out (run-staged
                          project {} "sh" "-c"
                          "find . -name .git -prune -o -type f -print | LC_ALL=C sort"))))
            (is (= files
                   (:out (run-staged
                          project {} "sh" "-c"
                          "git ls-files -z | tr \"\\0\" \"\\n\" | sed s,^,./, | LC_ALL=C sort"))))))))
    (testing "does not have a file with a staged deletion"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "b.txt" "")
          (git! project "add" "b.txt")
          (git! project "rm" "--quiet" "--cached" "a.txt")
          (is (= "b.txt\n" (:out (run-staged project {} "ls")))))))
    (testing "has a file that a sparse checkout omits from the work tree"
      (with-project
        (fn [{:keys [repo] :as project}]
          (git! project "update-index" "--skip-worktree" "a.txt")
          (fs/delete (fs/path repo "a.txt"))
          (is (= "first\n"
                 (:out (run-staged project {} "cat" "a.txt")))))))))

(deftest commit-test
  ;; Git gives the hook a different index for each form of the commit command.
  (testing "in a pre-commit hook, the staged run"
    (testing "gives the index content for a normal commit"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "b.txt" "")
          (git! project "add" "b.txt")
          (write-file! repo "a.txt" "unstaged\n")
          (is (= {:exit 0 :out "first\n"}
                 (select-keys (commit project "cat a.txt") [:exit :out]))))))
    (testing "gives the work tree content for commit -a"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "a.txt" "second\n")
          (is (= {:exit 0 :out "second\n"}
                 (select-keys (commit project "cat a.txt" "-a")
                              [:exit :out]))))))
    (testing "gives only the named paths for commit -- path"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "a.txt" "second\n")
          (write-file! repo "b.txt" "")
          (git! project "add" "b.txt")
          (is (= {:exit 0 :out "a.txt\nsecond\n"}
                 (select-keys (commit project "ls; cat a.txt" "--" "a.txt")
                              [:exit :out]))))))
    (testing "has an intent-to-add file only if git will commit it"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "a.txt" "second\n")
          (write-file! repo "new.txt" "new\n")
          (write-file! repo "gone.txt" "")
          (git! project "add" "a.txt")
          (git! project "add" "--intent-to-add" "new.txt" "gone.txt")
          (fs/delete (fs/path repo "gone.txt"))
          (is (= "a.txt\n" (:out (commit project "ls"))))
          (is (= "a.txt\nnew.txt\n" (:out (commit project "ls" "-a")))))))
    (testing "stops the commit when the command fails"
      (with-project
        (fn [{:keys [repo] :as project}]
          (write-file! repo "a.txt" "second\n")
          (is (not= 0 (:exit (commit project "exit 3" "-a"))))
          (is (= "1\n"
                 (:out (git! project "rev-list" "--count" "HEAD")))))))))

(deftest environment-test
  ;; A variable that connects a process to the project repository must not
  ;; reach the command.  Babashka could then replace the index of the project.
  (testing "the staged run"
    (testing "removes the variables that select a repository, and no other"
      (with-project
        (fn [project]
          (let [{:keys [exit out]}
                (run-staged project
                            {"GIT_DIR" ".git"
                             "GIT_WORK_TREE" "."
                             "GIT_INDEX_FILE" ".git/index"
                             "GIT_PREFIX" ""
                             "GIT_CONFIG_PARAMETERS" "'user.name=Other'"
                             "GIT_AUTHOR_NAME" "Author"}
                            "env")
                names (into #{} (map #(first (str/split % #"=" 2)))
                            (str/split-lines out))
                local (str/split-lines
                       (:out (git! project "rev-parse" "--local-env-vars")))]
            (is (= 0 exit))
            (is (contains? (set local) "GIT_INDEX_FILE"))
            (is (empty? (filter names local)))
            (is (contains? names "GIT_AUTHOR_NAME"))))))))

(deftest isolation-test
  ;; The gate must not change the project, also when the command writes files
  ;; and changes its own index.
  (testing "the staged run changes no file of the project or its repository"
    (with-project
      (fn [{:keys [repo tmp] :as project}]
        (write-file! repo "a.txt" "staged\n")
        (git! project "add" "a.txt")
        (write-file! repo "a.txt" "unstaged\n")
        (write-file! repo "untracked.txt" "")
        (let [before (file-contents repo)]
          (doseq [status [0 3]]
            (is (= status
                   (:exit (run-staged
                           project {} "sh" "-c"
                           (str "echo x > a.txt; echo y > new.txt; git add .;"
                                " exit " status)))))
            (is (= before (file-contents repo)))
            (is (empty? (fs/list-dir tmp)))))))))

(deftest failure-test
  ;; A failure of the program must not give a pass or run the command.
  (testing "the staged run"
    (testing "fails with the usage when there is no command"
      (with-project
        (fn [project]
          (let [{:keys [exit err]} (run-staged project {})]
            (is (= 1 exit))
            (is (str/starts-with? err "Usage: "))))))
    (testing "fails when the command does not exist"
      (with-project
        (fn [project]
          (is (= 127 (:exit (run-staged project {} "no-such-command")))))))
    (testing "does not run the command when the index cannot be read"
      (with-project
        (fn [{:keys [repo tmp] :as project}]
          (write-file! repo ".git/index" "not an index")
          (let [{:keys [exit out err]} (run-staged project {} "echo" "ran")]
            (is (= 1 exit))
            (is (= "" out))
            (is (str/includes? err "cannot write the staged files"))
            (is (empty? (fs/list-dir tmp)))))))
    (testing "does not run the command when git fails"
      (doseq [[subcommand message]
              {"rev-parse" "cannot list the git variables"
               "init" "cannot make the temporary repository"}]
        (testing (str "for " subcommand)
          (with-project
            (fn [{:keys [tmp] :as project}]
              (let [{:keys [exit out err]}
                    (run-staged project (failing-git project subcommand)
                                "echo" "ran")]
                (is (= 1 exit))
                (is (= "" out))
                (is (str/includes? err message))
                (is (empty? (fs/list-dir tmp)))))))))
    (testing "does not run the command when there is no temporary directory"
      (with-project
        (fn [{:keys [tmp] :as project}]
          (fs/delete tmp)
          (let [{:keys [exit out err]} (run-staged project {} "echo" "ran")]
            (is (= 1 exit))
            (is (= "" out))
            (is (str/includes? err "cannot make a temporary directory"))))))
    (testing "keeps the status of the command when the deletion fails"
      (with-project
        (fn [{:keys [tmp] :as project}]
          (doseq [status [0 3]]
            (let [{:keys [exit err]}
                  (run-staged project {} "sh" "-c"
                              (str "mkdir d; touch d/f; chmod 500 d; exit "
                                   status))]
              (is (= status exit))
              (is (str/includes? err "run-staged: cannot delete"))))
          ;; Let the test delete its own files.
          (process/shell "chmod" "-R" "u+w" tmp))))))
