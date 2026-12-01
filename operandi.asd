;;;; operandi.asd
;;;;
;;;; operandi — a Lisp-native ReAct agent loop ("Claude Code in Lisp").
;;;;
;;;; A small local LLM or a frontier model (via OpenRouter) drives a
;;;; tool-calling loop against the OpenAI-compatible chat-completions
;;;; protocol: read/write/edit files, run shell, search code and the
;;;; web, and — the sharp edge — Eval arbitrary Common Lisp in the
;;;; running SBCL image, so the agent can call straight into whatever
;;;; domain packages the host application has loaded.
;;;;
;;;; Load with:  (asdf:load-system :operandi)   ; or (ql:quickload :operandi)
;;;; then run:   (operandi.engine:run "your task here")

(asdf:defsystem "operandi"
  :description "Lisp-native ReAct agent loop with an Eval-into-the-image tool."
  :author "ynniv"
  :license "MIT"
  :version "0.1.0"
  ;; NOT HERE, on purpose: illatio (the in-image model, --illatio) and lispqr (payment QR codes) are reached
  ;; by name when loaded -- bin/operandi bakes both into its core -- so an image without them (a phone)
  ;; carries neither; sqlite (the audit log, store.lisp) the same way.  babel, quri and cl-base64 were a few lines each (http.lisp, safefetch.lisp).
  :depends-on ("json-simple"
               "seal/http"      ; pure-CL HTTP/TLS (on natrium) -- replaced dexador, which was
                                ; the only way FFI entered this stack (cl+ssl, iolib, static-vectors)
               "cl-sev-snp"     ; AMD SEV-SNP / AWS Nitro attestation verification, pure CL --
                                ; what makes :PPQ --confidential-tinfoil a local trust decision, not a promise
               "cl-sev-snp/kds" ; ...plus the AMD KDS fetch for the ARK/ASK chain
               "natrium"        ; X25519 and ChaCha20-Poly1305 for Maple's enclave sessions
               "witness"        ; signed `routed' statements: where Maple sends each model
               "comb"           ; the org's regex library (cl-ppcre's API) -- replaced cl-ppcre
               "bordeaux-threads"
               "png-pure"       ; pure-CL PNG encoder (cram's deflate) -- QR image for :open
               "pigment"        ; pure-CL image decoders -- pictures shrunk before they go to a model
               "quill")         ; pure-CL line editor for the REPL prompt -- replaced linedit
  :serial nil
  :components
  ((:module "src"
    :components
    ((:file "env")                                            ; operandi.env
     (:file "text")                                           ; operandi.text
     (:file "http")                                           ; operandi.http
     (:file "payments" :depends-on ("http"))                  ; operandi.payments
     (:file "ppq"      :depends-on ("http"))                  ; operandi.ppq
     (:file "maple"    :depends-on ("http"))                  ; operandi.maple (attested OpenSecret transport)
     (:file "llm"      :depends-on ("http" "ppq" "maple"))    ; operandi.llm
     (:file "actor")                                          ; operandi.actor
     (:file "store")                                          ; operandi.store
     (:file "search"   :depends-on ("env" "http" "llm"))            ; operandi.search
     (:file "safefetch" :depends-on ("http" "llm" "text"))    ; operandi.safefetch
     (:file "hooks"    :depends-on ("store"))                 ; operandi.hooks
     (:file "tools"    :depends-on ("llm" "search" "hooks" "safefetch" "text"))  ; operandi.tools
     (:file "mcp"      :depends-on ("http" "llm" "tools" "text"))                ; operandi.mcp (MCP client)
     (:file "engine"   :depends-on ("env" "http" "llm" "tools" "hooks" "safefetch"))   ; operandi.engine
     (:file "subagent" :depends-on ("env" "llm" "tools" "engine"))  ; operandi.subagent
     (:file "cron"     :depends-on ("engine"))                ; operandi.cron
     (:file "session"  :depends-on ("llm"))                   ; operandi.session
     (:file "sessiontree")                                    ; operandi.sessiontree
     (:file "rc"       :depends-on ("store"))                 ; operandi.rc (Marmot mirror; cl-marmot loaded at run time)
     (:file "tui"      :depends-on ("engine" "tools" "llm" "hooks" "session" "subagent" "rc"))  ; operandi.tui
     (:file "acp"      :depends-on ("actor" "store" "engine" "tools" "llm" "hooks" "session")))))  ; operandi.acp
  :in-order-to ((test-op (test-op "operandi/test"))))

;;; Optional: a headless agent that chats over Nostr private DMs (NIP-17). Kept a
;;; SEPARATE system so the core stays dependency-light — this one pulls cl-nostr
;;; (github.com/modus-lisp/cl-nostr) for the wire mechanics.
;;;   (asdf:load-system "operandi/nostr")  ; then (operandi.nostr:run-loop :nip05 "you@example.com")
(asdf:defsystem "operandi/nostr"
  :description "Headless operandi agent over Nostr NIP-17 private DMs."
  :author "ynniv"
  :license "MIT"
  :depends-on ("operandi" "cl-nostr" "bordeaux-threads")
  :pathname "nostr"
  :serial t
  :components ((:file "nostr")))                              ; operandi.nostr

;;; Every test, each in a fresh Lisp with a time limit: the inspect/ oracle suites, t/'s Lisp
;;; tests, the launcher a person types (bin/operandi, its core built in a scratch directory),
;;; and on macOS the sandbox launcher's profile.  bin/test runs it.  The suites are scripts
;;; that load operandi themselves, and inspect/self-improve.sh runs them against another
;;; checkout's code (OPERANDI.TEST-SUITES:FITNESS), so each needs a Lisp of its own.
(asdf:defsystem "operandi/test"
  :description "operandi's tests: oracle suites, t/ tests, the launcher, the sandbox profile."
  :author "ynniv"
  :license "MIT"
  :depends-on ("operandi" (:feature :sbcl "sb-posix"))
  :components ((:module "t" :components ((:file "suites"))))
  ;; RUN signals an error on a failure: test-op ignores what PERFORM returns.
  :perform (test-op (o c) (uiop:symbol-call '#:operandi.test-suites '#:run)))
