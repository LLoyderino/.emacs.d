;; -*- lexical-binding: t; -*-

;; Increase garbage collection threshold during startup (50MB)
(setq gc-cons-threshold (* 50 1024 1024))

;; Temporarily disable package profile loading during startup for speed
(setq package-enable-at-startup nil)

;; De-clutter UI before frame creation to avoid startup flashing
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(setq inhibit-startup-screen t
      inhibit-startup-message t)
