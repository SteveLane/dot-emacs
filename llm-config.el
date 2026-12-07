;; -*- lexical-binding: t; -*-
;; Time-stamp: <2026-12-07 11:28:49 (lanes1)>
(use-package mcp
  :ensure t
  :after gptel
  :custom (mcp-hub-servers
           `(("org-roam" . (:command "npx"
                                     :args ("-y" "@modelcontextprotocol/server-filesystem" "--read-only")
                                     :roots (,(expand-file-name org-roam-directory))
                                     ))
             )
           )
  :config (require 'mcp-hub)
  :hook (after-init . mcp-hub-start-all-server)
  )

(use-package gptel-integrations
  :after (gptel mcp)
  )
