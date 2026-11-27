{$i ../codebot/codebot.inc}

{ The simulation package links its C libraries statically from the libs
  folder beside this file, in a folder named for the target cpu and os, such
  as libs/x86_64-linux. The codebot_simulation package adds that folder to the
  library path of programs which use it. }
