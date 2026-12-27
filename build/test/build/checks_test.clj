(ns build.checks-test
  (:require
   [babashka.fs :as fs]
   [babashka.process :as process]
   [build.checks :as checks]
   [build.git-env :as git-env]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

;; The tests use real git repositories and real commands in temporary
;; directories.  They need git and a POSIX shell, but no check tool.

(defn- write-file! [dir path content]
  (let [file (fs/path dir path)]
    (fs/create-dirs (fs/parent file))
    (spit (fs/file file) content)
    file))

(defn- with-repository
  "Call f with a temporary git repository in which paths are tracked."
  [paths f]
  (fs/with-temp-dir [dir {}]
    (let [opts {:dir (str dir) :out :string :env (git-env/isolated-env)}
          git! (fn [& args] (apply process/shell opts "git" args))]
      (git! "init" "--quiet")
      (doseq [path paths]
        (write-file! dir path ""))
      ;; --force makes the result independent of the ignore rules of the user.
      (when (seq paths)
        (apply git! "add" "--force" "--" paths))
      (f dir))))

(defn- failure
  "Return the message of the failure of f, or nil if f does not fail.
  The failure must have an exit status for Babashka."
  [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo e
      (when (= 1 (:babashka/exit (ex-data e)))
        (ex-message e)))))

(deftest source-set-test
  ;; The source set is complete with no configuration, and contains tracked
  ;; files only.
  (testing "source-set"
    (testing "contains the tracked files with each source extension"
      (with-repository ["a/x.clj" "a/x.cljc" "a/x.cljs" "a/x.edn"
                        "a/x.md" "a/x.java" "a/xclj"]
        (fn [dir]
          (is (= ["a/x.clj" "a/x.cljc" "a/x.cljs" "a/x.edn"]
                 (checks/source-set dir))))))
    (testing "contains hidden files, root files and files in a new directory"
      (with-repository [".hidden/config.edn" "components/new/src/n.clj"
                        "deps.edn"]
        (fn [dir]
          (is (= [".hidden/config.edn" "components/new/src/n.clj" "deps.edn"]
                 (checks/source-set dir))))))
    (testing "contains a path with a space and a non-ASCII character"
      (with-repository ["a b/é.clj"]
        (fn [dir]
          (is (= 1 (count (checks/source-set dir))))
          (is (fs/exists? (fs/path dir (first (checks/source-set dir))))))))
    (testing "does not contain the clj-kondo imports"
      (with-repository [".clj-kondo/config.edn"
                        ".clj-kondo/imports/lib/config.edn"]
        (fn [dir]
          (is (= [".clj-kondo/config.edn"] (checks/source-set dir))))))
    (testing "does not contain an untracked file or an absent tracked file"
      (with-repository ["absent.clj" "present.clj"]
        (fn [dir]
          (write-file! dir "untracked.clj" "")
          (fs/delete (fs/path dir "absent.clj"))
          (is (= ["present.clj"] (checks/source-set dir))))))))

(deftest document-set-test
  ;; The document set has the same rules, with the Markdown extension.
  (testing "document-set"
    (testing "contains the tracked Markdown files only"
      (with-repository [".claude/CLAUDE.md" "README.md" "docs/a.md" "x.clj"]
        (fn [dir]
          (write-file! dir "untracked.md" "")
          (is (= [".claude/CLAUDE.md" "README.md" "docs/a.md"]
                 (checks/document-set dir))))))
    (testing "accepts non-ASCII text and other punctuation in a name"
      (with-repository ["a]b.md" "docs/a:b {c}.md"]
        (fn [dir]
          (write-file! dir "a]b.md" "é → \uFFFD 😀\n")
          (is (= ["a]b.md" "docs/a:b {c}.md"]
                 (checks/document-set dir))))))))

(deftest file-set-failure-test
  ;; A set that a check cannot use must fail, and never give an empty pass.
  (testing "a file set fails"
    (testing "when it is empty, and names the set"
      (with-repository ["x.java"]
        (fn [dir]
          (is (= "The source set has no files."
                 (failure #(checks/source-set dir))))
          (is (= "The document set has no files."
                 (failure #(checks/document-set dir)))))))
    (testing "when a path starts with '-', and names the file"
      (with-repository ["-x.clj" "y.clj"]
        (fn [dir]
          (is (str/includes? (str (failure #(checks/source-set dir)))
                             "-x.clj")))))
    (testing "when lychee would not read a document name as a literal path"
      (doseq [path ["docs/[id].md" "docs/a*.md" "docs/a?.md"
                    "https:/example.com/a.md"]]
        (with-repository ["README.md" path]
          (fn [dir]
            (is (= (str "The document set has a path that lychee reads as a"
                        " glob pattern or a URL: " path)
                   (failure #(checks/document-set dir))))))))
    (testing "when a document is not valid UTF-8, and names the file"
      (with-repository ["README.md" "docs/a.md"]
        (fn [dir]
          (fs/write-bytes (fs/path dir "docs/a.md")
                          (byte-array (map unchecked-byte [0xFF 0xFE 0x0A])))
          (is (= (str "The document set has a file that is not valid UTF-8:"
                      " docs/a.md")
                 (failure #(checks/document-set dir)))))))
    (testing "outside a git work tree, and gives the git message"
      (fs/with-temp-dir [dir {}]
        (is (str/includes? (str (failure #(checks/source-set dir)))
                           "not a git repository"))))))

(deftest stated-version-test
  ;; The version statement has one `name version` line for each tool.
  (testing "stated-version"
    (testing "gives the version of the named tool"
      (is (= "0.16.4"
             (#'checks/stated-version "clj-kondo 2026.04.15\ncljfmt 0.16.4\n"
                                      "cljfmt"))))
    (testing "gives nil for an absent tool or a line that is not valid"
      (doseq [statement ["" "cljfmt-x 0.16.4" "cljfmt" "cljfmt  0.16.4"
                         "cljfmt v0.16.4" "cljfmt 0.16.4-rc1" "cljfmt 16"
                         "cljfmt 0.16.4 # comment"
                         "cljfmt 0.16.4\ncljfmt 0.17.0"]]
        (is (nil? (#'checks/stated-version statement "cljfmt"))
            (pr-str statement))))))

(deftest output-version-test
  ;; The tools have different output formats.
  (testing "output-version"
    (testing "reads the output of each tool"
      (doseq [[output number] [["babashka v1.13.232\n" "1.13.232"]
                               ["clj-kondo v2026.04.15\n" "2026.04.15"]
                               ["cljfmt 0.16.4\n" "0.16.4"]
                               ["lychee 0.24.2\n" "0.24.2"]]]
        (is (= {:number number :suffix ""} (#'checks/output-version output)))))
    (testing "gives the suffix"
      (is (= {:number "0.16.4" :suffix "-rc1"}
             (#'checks/output-version "cljfmt 0.16.4-rc1 (build 7)"))))
    (testing "gives nil when there is no version"
      (is (nil? (#'checks/output-version "")))
      (is (nil? (#'checks/output-version "unknown option 7"))))))

(deftest sufficient-test
  ;; Versions compare by decimal segment, and a suffix is a pre-release.
  (testing "sufficient?"
    (doseq [[installed stated expected]
            [["0.16.4" "0.16.4" true]
             ["0.17" "0.16.4" true]
             ["0.16.10" "0.16.4" true]
             ["0.16.3" "0.16.4" false]
             ["0.16" "0.16.4" false]
             ["0.16" "0.16.0" true]
             ["0.16.0" "0.16" true]
             ["2026.4.15" "2026.04.15" true]
             ["2026.04.15" "2026.4.15" true]
             ["0.16.4-rc1" "0.16.4" false]
             ["0.16.4-SNAPSHOT" "0.16.4" false]
             ["0.17.0-rc1" "0.16.4" true]]]
      (testing (str "is " expected " for " installed " when " stated
                    " is stated")
        (is (= expected
               (#'checks/sufficient? (#'checks/output-version installed)
                                     stated)))))))

(defn- gate-failure
  "Return the failure message of the tool gate for a tool in a temporary
  directory.  The tool is a shell script with the given body, or is absent if
  body is nil.  Statement is a function of the tool name."
  [body statement]
  (fs/with-temp-dir [dir {}]
    (let [tool (str (fs/path dir "some-tool"))]
      (when body
        (write-file! dir "some-tool" (str "#!/bin/sh\n" body "\n"))
        (fs/set-posix-file-permissions tool "rwxr-xr-x"))
      (when statement
        (write-file! dir "tool-versions.txt" (statement tool)))
      (some-> (failure #(checks/check-tool! dir tool))
              (str/replace tool "some-tool")))))

(deftest check-tool-test
  ;; The gate must fail for each tool that is not known to be sufficient, and
  ;; name the tool and the necessary version.
  (let [states-1-2 #(str % " 1.2\n")
        necessary "some-tool 1.2 or newer is necessary"
        no-statement
        "tool-versions.txt does not state a valid version of some-tool."]
    (testing "check-tool!"
      (testing "accepts the stated version and a newer version"
        (is (nil? (gate-failure "echo some-tool v1.2" states-1-2)))
        (is (nil? (gate-failure "echo some-tool v1.3" states-1-2))))
      (testing "fails for an older version"
        (is (= (str necessary ", but version 1.1 is installed.")
               (gate-failure "echo some-tool v1.1" states-1-2))))
      (testing "fails for a missing tool"
        (is (str/starts-with? (str (gate-failure nil states-1-2))
                              (str necessary ", but it cannot start"))))
      (testing "fails when the version is not readable"
        (is (= (str necessary ", but its version cannot be read.")
               (gate-failure "echo hello" states-1-2)
               (gate-failure "echo some-tool v1.2; exit 1" states-1-2))))
      (testing "fails when the statement or the line of the tool is absent"
        (is (= no-statement
               (gate-failure "echo some-tool v1.2" nil)
               (gate-failure "echo some-tool v1.2"
                             (constantly "other 1.2\n"))))))))

;; The calls to the real clj-kondo have no automated test, because the suite must
;; not need a check tool.
(deftest code-lint-test
  ;; The task always lints the complete source set, so an argument is an error
  ;; and not a silent request for a smaller set.
  (testing "code-lint"
    (testing "fails for an argument, and gives the usage"
      (is (str/starts-with? (str (failure #(checks/code-lint ["src"])))
                            "Usage: bb code-lint")))))

(deftest version-copies-test
  ;; Two files copy versions from the version statement.  An edit of only one
  ;; of the files must fail here.
  (let [lines (str/split-lines (slurp "tool-versions.txt"))]
    (testing "the version statement"
      (testing "has the four names in order"
        (is (= ["babashka" "clj-kondo" "cljfmt" "lychee"]
               (mapv #(first (str/split % #" ")) lines))))
      (testing "agrees with :min-bb-version in bb.edn"
        (is (= (#'checks/stated-version (str/join "\n" lines) "babashka")
               (:min-bb-version (edn/read-string (slurp "bb.edn"))))))
      (testing "agrees with the lines in .claude/CLAUDE.md"
        (is (= lines
               (filterv #(re-find #"^(?:babashka|clj-kondo|cljfmt|lychee) v?\d"
                                  %)
                        (str/split-lines (slurp ".claude/CLAUDE.md")))))))))
