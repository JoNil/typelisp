;; package_git_remote_tests.tl - Unit tests for general Git remote URL
;; security/normalization and optional subdir validation.
(import package_git_remote as git_remote)
(import stdlib.byte_buf)
(cfg test (import stdlib.string))
(cfg test (import stdlib.test))

(cfg
  test
  (define (expect-normalized [raw : (& str)] [expected : (& str)]) : unit
    (match (git_remote.normalize-git-remote raw)
      [(Ok actual)
        (test.assert-string-eq (& actual) expected "normalized remote mismatch")
        (test.assert-true
          (git_remote.git-remote? (& actual))
          "normalized remote must satisfy git-remote?")]
      [(Err message)
        (test.assert-true
          false
          (string.concat3-borrowed
            "expected normalized URL, got error: "
            (& message)
            ""))])))

(cfg
  test
  (define (expect-rejected [raw : (& str)]) : unit
    (match (git_remote.normalize-git-remote raw)
      [(Ok actual)
        (test.assert-true
          false
          (string.concat3-borrowed
            "expected URL rejection, got: "
            (& actual)
            ""))]
      [(Err _)
        (test.assert-true
          (not (git_remote.git-remote? raw))
          "rejected URL must not satisfy git-remote?")])))

(cfg
  test
  (define (expect-normalized-loopback [raw : (& str)] [expected : (& str)]) : unit
    (match (git_remote.normalize-git-remote-with-loopback raw true)
      [(Ok actual)
        (test.assert-string-eq
          (& actual)
          expected
          "normalized loopback remote mismatch")
        (test.assert-true
          (git_remote.git-remote-with-loopback? (& actual) true)
          "normalized loopback remote must satisfy git-remote-with-loopback? true")
        (test.assert-true
          (not (git_remote.git-remote-with-loopback? (& actual) false))
          "loopback http remote must not pass default strict https check")]
      [(Err message)
        (test.assert-true
          false
          (string.concat3-borrowed
            "expected normalized loopback URL, got error: "
            (& message)
            ""))])))

(cfg
  test
  (define (expect-rejected-loopback [raw : (& str)]) : unit
    (match (git_remote.normalize-git-remote-with-loopback raw true)
      [(Ok actual)
        (test.assert-true
          false
          (string.concat3-borrowed
            "expected loopback URL rejection, got: "
            (& actual)
            ""))]
      [(Err _)
        (test.assert-true
          (not (git_remote.git-remote-with-loopback? raw true))
          "rejected URL must not satisfy git-remote-with-loopback?")])))

(test
  package-git-remote-normalization
  (expect-normalized
    "https://github.com/owner/repo"
    "https://github.com/owner/repo.git")
  (expect-normalized
    "https://github.com/JoNil-Botta/typelisp-lint.git"
    "https://github.com/JoNil-Botta/typelisp-lint.git")
  (expect-normalized
    "HTTPS://Git.Example.TEST:443/Team/Sub/Lib"
    "https://git.example.test/Team/Sub/Lib.git")
  (expect-normalized
    "https://Git.Example.Test:8443/team/lib/"
    "https://git.example.test:8443/team/lib.git")
  ;; Loopback IP literals require explicit opt-in and are rejected by default.
  (expect-rejected "http://127.0.0.1:8080/team/lib")
  (expect-rejected "http://127.0.0.1:80/team/lib")
  (expect-rejected "http://[::1]:8443/team/lib.git")
  (expect-normalized-loopback
    "http://127.0.0.1:8080/team/lib"
    "http://127.0.0.1:8080/team/lib.git")
  (expect-normalized-loopback
    "http://127.0.0.1:80/team/lib"
    "http://127.0.0.1/team/lib.git")
  (expect-normalized-loopback
    "http://[::1]:8443/team/lib.git"
    "http://[::1]:8443/team/lib.git")
  ;; localhost is NEVER accepted for cleartext http://, even with loopback opt-in.
  (expect-rejected "http://localhost:9000/org/repo")
  (expect-rejected "http://LOCALHOST:9000/org/repo")
  (expect-rejected-loopback "http://localhost:9000/org/repo")
  (expect-rejected-loopback "http://LOCALHOST:9000/org/repo")
  ;; Non-normalized forms must not pass git-remote? directly.
  (test.assert-true
    (not (git_remote.git-remote? "https://GIT.EXAMPLE.TEST/team/lib.git"))
    "uppercase host must not be canonical")
  (test.assert-true
    (not (git_remote.git-remote? "https://git.example.test:443/team/lib.git"))
    "explicit :443 must not be canonical")
  (test.assert-true
    (not (git_remote.git-remote? "https://git.example.test/team/lib"))
    "missing .git must not be canonical")
  (test.assert-true
    (not (git_remote.git-remote? "https://git.example.test/team/lib.git?x=1"))
    "query must not be canonical")
  (test.assert-true
    (git_remote.github-remote? "https://github.com/owner/repo.git")
    "github-remote? stays true for GitHub URLs")
  (test.assert-true
    (not (git_remote.github-remote? "https://git.example.test/owner/repo.git"))
    "github-remote? stays false for non-GitHub URLs"))

(test
  package-git-remote-security-rejections
  ;; Credentials
  (expect-rejected "https://user:pass@git.example.test/team/lib.git")
  (expect-rejected "https://token@github.com/owner/repo.git")
  (expect-rejected "http://user@127.0.0.1:8080/team/lib.git")
  (expect-rejected-loopback "http://user@127.0.0.1:8080/team/lib.git")
  ;; Query strings and fragments must be rejected (no credential smuggling).
  (expect-rejected "https://git.example.test:8443/team/lib.git?token=secret")
  (expect-rejected "https://git.example.test:8443/team/lib.git#frag")
  (expect-rejected "https://git.example.test:8443/team/lib?token=secret#frag")
  (expect-rejected "https://github.com/owner/repo.git?token=secret")
  (expect-rejected-loopback "http://127.0.0.1:8080/team/lib?token=secret")
  ;; Non-loopback http://, un-opted-in loopback http://, localhost, and non-http schemes
  (expect-rejected "http://git.example.test/team/lib.git")
  (expect-rejected "http://github.com/owner/repo.git")
  (expect-rejected "http://127.0.0.1:8080/team/lib.git")
  (expect-rejected "http://[::1]:8080/team/lib.git")
  (expect-rejected "http://127.0.0.2:8080/team/lib.git")
  (expect-rejected-loopback "http://127.0.0.2:8080/team/lib.git")
  (expect-rejected "http://localhost:8080/team/lib.git")
  (expect-rejected-loopback "http://localhost:8080/team/lib.git")
  (expect-rejected "http://localhost.example.test/team/lib.git")
  (expect-rejected-loopback "http://localhost.example.test/team/lib.git")
  (expect-rejected "ssh://git.example.test/team/lib.git")
  (expect-rejected "git://git.example.test/team/lib.git")
  (expect-rejected "file:///tmp/repo.git")
  (expect-rejected "git@git.example.test:team/lib.git")
  ;; Invalid / empty / dot / traversal / control paths
  (expect-rejected "https://git.example.test")
  (expect-rejected "https://git.example.test/")
  (expect-rejected "https://git.example.test//")
  (expect-rejected "https://git.example.test/team//lib.git")
  (expect-rejected "https://git.example.test/team/../lib.git")
  (expect-rejected "https://git.example.test/./lib.git")
  (expect-rejected "https://git.example.test/team/..")
  (expect-rejected "https://git.example.test/team/%2e%2e/lib.git")
  (expect-rejected "https://git.example.test/team/%2Flib.git")
  (expect-rejected "https://git.example.test/.git")
  (expect-rejected "https://git.example.test/team/.GIT")
  (expect-rejected "https://git.example.test/team\\lib.git")
  (expect-rejected "https://git.example.test/team/lib\n.git")
  (expect-rejected "https://git.example.test/team/lib%00.git")
  (expect-rejected "https://git.example.test:0/team/lib.git")
  (expect-rejected "https://git.example.test:99999/team/lib.git")
  (let
    [with-nul : String
      (byte_buf.to-string
        (byte_buf.push
          (byte_buf.from-bytes
            (byte_buf.str-as-bytes "https://git.example.test/team/lib"))
          (cast 0 : u8)))]
    (expect-rejected (& with-nul))))

(test
  package-git-remote-subdir-validation
  (test.assert-true
    (git_remote.valid-subdir? "packages/sublib")
    "clean relative POSIX subdir should be valid")
  (test.assert-true
    (git_remote.valid-subdir? "sublib")
    "single segment subdir should be valid")
  (test.assert-true
    (git_remote.valid-subdir? "a/b-c/d_e.1")
    "nested subdir with dots/hyphens/underscores should be valid")
  (test.assert-true
    (not (git_remote.valid-subdir? ""))
    "empty subdir must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "/packages/sublib"))
    "leading slash must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages/sublib/"))
    "trailing slash must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages//sublib"))
    "empty segment must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "."))
    "dot segment must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? ".."))
    "parent traversal must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages/../sublib"))
    "embedded parent traversal must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages/./sublib"))
    "embedded dot segment must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages\\sublib"))
    "backslash must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "C:packages/sublib"))
    "colon must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? ".git"))
    ".git must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages/.GIT/sub"))
    "nested .git must be rejected")
  (test.assert-true
    (not (git_remote.valid-subdir? "packages/sub\nlib"))
    "control char must be rejected")
  (let
    [with-nul : String
      (byte_buf.to-string
        (byte_buf.push
          (byte_buf.from-bytes (byte_buf.str-as-bytes "packages/sub"))
          (cast 0 : u8)))]
    (test.assert-true
      (not (git_remote.valid-subdir? (& with-nul)))
      "NUL byte must be rejected")))