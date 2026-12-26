# Dired-seek
depth search at emacs buffer find every file into your OS just typing at emacs! 
I wrote latency and search engine part claude helped at the frontend side  (almost a nonsensical llm world salad but usable im improving:))


<img width="1474" height="1033" alt="Screenshot_2026-12-25_13-49-11" src="https://github.com/user-attachments/assets/6794c9c8-99f4-4313-b924-716f30e5ee6e" />

# Usage
 Package-Requires: ((emacs "30.1"))
 Usage:
 
-(require 'dired-seek)

-(keymap-set dired-mode-map "C-f" #'dired-seek)

-(keymap-global-set "C-c s" #'dired-seek)
