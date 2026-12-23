A real controlling terminal checks suspension, resumption and shutdown without
comparing screen images. Kernel stop notifications and alternate-screen control
sequences provide the checkpoints.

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

Updating one row of the screen should not redraw the others.

  $ ./pty_driver.exe unchanged-rows
  initial terminal mode is raw: true
  typing repaints unchanged rows: false
  exit status: 0
