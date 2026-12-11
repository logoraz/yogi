(defpackage :yogi/tests/base/paths
  (:use :cl)
  (:import-from :fiveam
                #:in-suite
                #:is
                #:test)
  (:import-from :yogi/tests/suite
                #:base-suite)
  (:import-from :yogi/tests/harness/env
                #:with-environment)
  (:import-from :yogi/base/paths
                #:cache-directory
                #:state-directory
                #:config-directory
                #:data-directory
                #:home-directory
                #:join-path
                #:normalize-path
                #:parent-directory
                #:path-segments
                #:resolve-path)
  (:documentation "Tests for YOGI/BASE/PATHS."))

(in-package :yogi/tests/base/paths)

(in-suite base-suite)


;;; Code:

(test normalize-path
  "Resolves . and .. and trailing slashes without touching the disk."
  (is (string= "/a/c" (normalize-path "/a/b/../c/./")))
  (is (string= "/" (normalize-path "/")))
  (is (string= "/" (normalize-path "/..")))
  (is (string= "/a/b" (normalize-path "//a///b"))))

(test normalize-path-home
  "A leading ~ is the home directory."
  (let ((home (home-directory)))
    (is (string= home (normalize-path "~")))
    (is (string= (join-path home "x") (normalize-path "~/x")))))

(test parent-and-join
  "The parent of the root is the root, and joining avoids a double slash."
  (is (string= "/a" (parent-directory "/a/b")))
  (is (string= "/" (parent-directory "/a")))
  (is (string= "/" (parent-directory "/")))
  (is (string= "/a" (join-path "/" "a")))
  (is (string= "/a/b" (join-path "/a" "b"))))

(test path-segments
  "A path is split into the places on the way to it."
  (is (equal '(("/" . "/") ("a" . "/a") ("b" . "/a/b"))
             (path-segments "/a/b")))
  (is (equal '(("/" . "/")) (path-segments "/")))
  (is (equal '(("/" . "/") ("a" . "/a")) (path-segments "/a/x/.."))))

(test resolve-path
  "Absolute text stands as it is; other text is taken from the base."
  (is (string= "/a/b" (resolve-path "/a/b/" "/x")))
  (is (string= "/x/a/b" (resolve-path "a/b" "/x")))
  (is (string= "/x" (resolve-path "" "/x")))
  (is (string= "/a" (resolve-path "../a" "/x")))
  (is (string= (home-directory)
               (resolve-path "~" "/x"))))

(test xdg-directories
  "Each directory is under its XDG variable, else under the home."
  (with-environment ("XDG_DATA_HOME" "/tmp/xdg-data/")
    (is (string= "/tmp/xdg-data/yogi" (data-directory))))
  (with-environment ("XDG_CONFIG_HOME" "/tmp/xdg-config")
    (is (string= "/tmp/xdg-config/yogi" (config-directory))))
  (with-environment ("XDG_CACHE_HOME" "/tmp/xdg-cache")
    (is (string= "/tmp/xdg-cache/yogi" (cache-directory))))
  (with-environment ("XDG_STATE_HOME" "/tmp/xdg-state")
    (is (string= "/tmp/xdg-state/yogi" (state-directory))))
  (with-environment ("XDG_STATE_HOME" nil)
    (is (string= (join-path (home-directory) ".local/state/yogi")
                 (state-directory))))
  (with-environment ("XDG_DATA_HOME" nil)
    (is (string= (join-path (home-directory) ".local/share/yogi")
                 (data-directory))))
  (with-environment ("XDG_CONFIG_HOME" "")
    (is (string= (join-path (home-directory) ".config/yogi")
                 (config-directory))))
  (with-environment ("XDG_CACHE_HOME" nil)
    (is (string= (join-path (home-directory) ".cache/yogi")
                 (cache-directory)))))
