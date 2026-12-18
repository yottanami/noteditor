;;; plugins/c-cpp/core.el --- C and C++: clangd and lldb -*- lexical-binding: t; -*-
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;
;;; Commentary:
;; LSP via clangd; debugging through LLVM's DAP adapter, lldb-dap.
;;; Code:
(require 'lib/pkg/core)
(require 'core/utils)

(defun c-cpp/initialize ()
  "Initialize Noteditor's c-cpp plugin."
  (noteditor-register-language 'c-cpp
    '(c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook)
    '(c cpp))
  ;; C/C++ via LLVM's DAP adapter (bundled: pkgs.lldb -> `lldb-dap').  Chosen
  ;; over dap-cpptools, which downloads the VS Code extension at runtime.
  (with-eval-after-load 'dap-mode
    (require 'dap-lldb)
    (setq dap-lldb-debug-program '("lldb-dap"))))

(provide 'plugins/c-cpp/core)
;;; plugins/c-cpp/core.el ends here
