A real controlling terminal checks suspension, resumption and shutdown without
comparing screen images. Kernel stop notifications and alternate-screen control
sequences provide the checkpoints.

The ASCII CLI option reaches the real terminal renderer, including the help
frame and logo.

  $ ./pty_driver.exe ascii
  initial terminal mode is raw: true
  initial screen uses ASCII decorations: true
  help (including logo and frame) uses ASCII decorations: true
  exit status: 0

  $ ./pty_driver.exe suspend-resume
  initial terminal mode is raw: true
  cycle 1 suspended with SIGSTOP: true
  cycle 1 suspension restores terminal: true
  cycle 1 resumption restores raw mode: true
  cycle 2 suspended with SIGSTOP: true
  cycle 2 suspension restores terminal: true
  cycle 2 resumption restores raw mode: true
  quit after resume: true
  exit status: 0
  shutdown restores terminal: true
  $ ./pty_driver.exe sigterm-while-stopped
  initial terminal mode is raw: true
  suspended with SIGSTOP: true
  suspension restores terminal: true
  exit status: 0
  shutdown restores terminal: true
  reentered alt-screen after SIGTERM: false
