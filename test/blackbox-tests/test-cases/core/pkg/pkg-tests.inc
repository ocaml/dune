(env
 (_
  (binaries ../../../utils/curl)
  (env-vars
   (DUNE_DEBUG_PACKAGE_LOGS 1))))

(cram
 (alias pkg)
 (applies_to :whole_subtree)
 (deps %{bin:git})
 (setup_scripts ../../core/pkg/helpers.sh))
