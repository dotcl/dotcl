;;; Loaded by an editor into the Lisp it starts in a terminal:
;;;   dotcl --load jack-in-lite.lisp repl
;;; Starts the DAP server for the editor from the environment (see
;;; DOTCL-DAP:JACK-IN) and leaves the REPL as it was.

(require "dotcl-dap")
(dotcl-dap:jack-in)
