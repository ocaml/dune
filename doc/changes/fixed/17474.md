- When a file restored from the shared cache in copy mode cannot be copied
  completely (for example because the disk is full), treat it as a cache miss
  and rebuild the target instead of failing the build and leaving a partial
  file in `_build`. (#PRB, @zitrono)
