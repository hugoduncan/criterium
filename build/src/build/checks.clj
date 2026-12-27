(ns build.checks
  "File sets and tool gate for the lint, format and link checks.

  Git gives the file sets, so a check examines tracked files only, and a new
  directory needs no configuration.  The tool gate compares an installed tool
  with the version that `tool-versions.txt` states.

  This namespace must load in Babashka and on the JVM.  Require only
  babashka.fs, babashka.process and Clojure namespaces that both supply."
  (:require
   [babashka.fs :as fs]
   [babashka.process :as process]
   [clojure.string :as str]))

(defn- fail!
  "Throw a failure with message.
  Babashka writes the message to the error stream and exits with status 1."
  [message]
  (throw (ex-info message {:babashka/exit 1})))

(defn- run-captured
  "Run command with the process opts, and return its :exit, :out and :err.
  Fail with message if the command cannot start."
  [opts command message]
  (try
    (apply process/sh opts command)
    (catch java.io.IOException e
      (fail! (str message ": " (ex-message e))))))

;;; File sets

(defn- git-output
  "Return the output of git with args.
  Fail with message and the git message if git fails."
  [opts args message]
  (let [{:keys [exit out err]} (run-captured opts
                                             (into ["git"] args)
                                             "Cannot run git")]
    (when-not (zero? exit)
      (fail! (str message ": " (str/trim err))))
    out))

(defn- repository-independent-env
  "Return the environment without the variables that select a repository.
  Git sets them for a command that it starts, for example in a rebase.  With
  them, git would not use the repository of the current directory."
  []
  (apply dissoc
         (into {} (System/getenv))
         (str/split-lines (git-output {}
                                      ["rev-parse" "--local-env-vars"]
                                      "Cannot list the git variables"))))

(defn- tracked-paths
  "Return the paths of the tracked files below dir, relative to dir."
  [dir]
  (let [out (git-output {:dir (str dir) :env (repository-independent-env)}
                        ["ls-files" "-z"]
                        "Cannot list the tracked files")]
    ;; Git lists a file with a merge conflict one time for each stage.
    (into [] (comp (remove str/blank?) (distinct)) (str/split out #"\u0000"))))

(defn- file-set
  "Return the tracked paths below dir that match include? and exist.
  Fail if there are none, or if a tool would read a path as an option."
  [dir set-name include?]
  (let [paths (filterv #(and (include? %) (fs/regular-file? (fs/path dir %)))
                       (tracked-paths dir))]
    (when (empty? paths)
      (fail! (str "The " set-name " set has no files.")))
    (when-let [path (some #(when (str/starts-with? % "-") %) paths)]
      (fail! (str "The " set-name " set has a path that starts with '-': "
                  path)))
    paths))

(defn- source-path? [path]
  (and (re-find #"\.(?:clj|cljc|cljs|edn)$" path)
       (not (str/starts-with? path ".clj-kondo/imports/"))))

(defn- document-path? [path]
  (str/ends-with? path ".md"))

(defn source-set
  "Return the paths of the tracked Clojure and EDN files that exist.
  The clj-kondo imports are not included.  Paths are relative to dir."
  ([] (source-set "."))
  ([dir] (file-set dir "source" source-path?)))

(defn- literal-input?
  "Return true if lychee reads path as a literal path.
  It reads other inputs as a glob pattern or as a URL."
  [path]
  (not (re-find #"[*?\[]|^[a-zA-Z][a-zA-Z0-9+.-]*:" path)))

(defn- valid-utf-8?
  "Return true if the content of file is valid UTF-8."
  [file]
  ;; Decoding replaces each invalid sequence, so the bytes then differ.
  (let [content (fs/read-all-bytes file)]
    (java.util.Arrays/equals
     ^bytes content
     (.getBytes (String. ^bytes content "UTF-8") "UTF-8"))))

(defn document-set
  "Return the paths of the tracked Markdown files that exist.
  Paths are relative to dir.  Fail if lychee would not examine a file: it only
  gives a warning, and the check would pass."
  ([] (document-set "."))
  ([dir]
   (let [paths (file-set dir "document" document-path?)]
     (when-let [path (first (remove literal-input? paths))]
       (fail! (str "The document set has a path that lychee reads as a glob"
                   " pattern or a URL: " path)))
     (when-let [path (first (remove #(valid-utf-8? (fs/path dir %)) paths))]
       (fail! (str "The document set has a file that is not valid UTF-8: "
                   path)))
     paths)))

;;; Tool gate

(def ^:private version-file "tool-versions.txt")

(defn- stated-version
  "Return the version of tool in the text of a version statement.
  Return nil if the tool does not have exactly one valid line."
  [statement tool]
  (let [prefix (str tool " ")
        lines (filterv #(str/starts-with? % prefix)
                       (str/split-lines statement))]
    (when (= 1 (count lines))
      (re-matches #"\d+(?:\.\d+)+" (subs (first lines) (count prefix))))))

(defn- output-version
  "Return the first version in the output of a tool, or nil if it has none.
  The result has the :number, and the :suffix that follows with no space."
  [output]
  (when-let [[_ number suffix] (re-find #"(\d+(?:\.\d+)+)(\S*)" output)]
    {:number number :suffix suffix}))

(defn- compare-numbers
  "Compare two version numbers by segment.  A missing segment is 0."
  [a b]
  (let [segments (fn [number] (mapv bigint (str/split number #"\.")))
        as (segments a)
        bs (segments b)
        size (max (count as) (count bs))
        pad (fn [xs] (into xs (repeat (- size (count xs)) 0N)))]
    (compare (pad as) (pad bs))))

(defn- sufficient?
  "Return true if the installed version is the stated version or newer.
  A suffix marks a version that comes before the version with no suffix."
  [{:keys [number suffix]} stated]
  (let [order (compare-numbers number stated)]
    (or (pos? order)
        (and (zero? order) (str/blank? suffix)))))

(defn check-tool!
  "Fail if tool is not installed with at least its stated version.
  The tool is the command that a check starts, and its name in the version
  statement of dir."
  ([tool] (check-tool! "." tool))
  ([dir tool]
   (let [file (fs/file dir version-file)
         stated (when (fs/regular-file? file)
                  (stated-version (slurp file) tool))
         _ (when-not stated
             (fail! (str version-file " does not state a valid version of "
                         tool ".")))
         necessary (str tool " " stated " or newer is necessary")
         {:keys [exit out]} (run-captured {:dir (str dir)}
                                          [tool "--version"]
                                          (str necessary
                                               ", but it cannot start"))
         installed (when (zero? exit) (output-version out))]
     (when-not installed
       (fail! (str necessary ", but its version cannot be read.")))
     (when-not (sufficient? installed stated)
       (fail! (str necessary ", but version "
                   (:number installed) (:suffix installed)
                   " is installed."))))))

;;; Lint

(defn code-lint
  "Lint the source set, and return the exit status of clj-kondo.
  The result depends on the tracked files only: the call uses no cache and no
  home configuration.  Fail if there are args."
  [args]
  (when (seq args)
    (fail! (str "Usage: bb code-lint\n"
                "  The task lints all source files and accepts no arguments.")))
  (check-tool! "clj-kondo")
  (:exit (process/shell {:continue true
                         :cmd (into ["clj-kondo"
                                     "--cache" "false" "--repro"
                                     "--lint"]
                                    (source-set))})))
