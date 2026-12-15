def logs($m):
  select(.cat == "log" and (.args.message | contains($m))) | .args;

def inlineTestPartitions:
  logs("inline-test partitions") | {library, mode, partitions};

def redactCommandTimes:
  walk(if type == "object" then
    with_entries(
      if .key | IN("dur", "real", "user", "system") then
        .value = "redacted"
      else . end)
    else . end);

def targets: (.target_files // []) + (.target_dirs // []);

def actionNames:
  select(.cat == "action") | .args.name? // empty;

def redactAnonymousActionPath:
  sub("^_build/.actions/default/[0-9a-f]+"; "_build/.actions/default/<action>");

def traceTargetFilesRedacted:
  (.args.target_files | values) | map(redactAnonymousActionPath);

def processes: select(.cat == "process" and .name == "finish");

def processesBrief:
    processes
  | .args
  | { prog: (.prog | sub(".*/"; "")), args: .process_args, exit };

def inlineTestProcesses:
    processesBrief
  | select(.prog == "inline-test-runner.bc");

def satSolveEvents: select(.cat == "sat" and .name == "solve");

def targetsMatchingFilter(f):
    processes
  | select(.args | targets | any(f))
  | .args
  | {target_files, target_dirs}
  | del(..|nulls);

def targetsMatching($m):
    processes
  | select(.args | targets | any(contains($m)))
  | .args
  | {target_files, target_dirs}
  | del(..|nulls);

def ruleTargets:
  (.targets.files // []) + (.targets.directories // []);

def pathMatches($path):
  . == $path or endswith("/" + $path);

def rulesMatchingTargetFilter(f):
  .[] | select((ruleTargets | any(f)));

def rulesMatchingTarget($path):
  rulesMatchingTargetFilter(pathMatches($path));

def depFileEntries:
  .[] | select(has("File")) | { kind: .File[0], path: .File[1] };

def depsFilePaths:
  depFileEntries | .path;

def depsFilePathsOfKind($kind):
  depFileEntries | select(.kind == $kind) | .path;

def depGlobEntries:
  .[] | select(has("glob")) | .glob
  | { dir_kind: .dir[0], dir: .dir[1], predicate, only_generated_files };

def depsGlobs:
  depGlobEntries;

def depsGlobEntriesWithPredicate($predicate):
  depGlobEntries | select(.predicate == $predicate);

def depsGlobDirsWithPredicate($predicate):
  depsGlobEntriesWithPredicate($predicate) | .dir;

def depsGlobPredicates:
  depGlobEntries | .predicate;

def ruleDepFileEntries:
  .deps | depFileEntries;

def ruleDepFilePaths:
  .deps | depsFilePaths;

def ruleDepFilePathsOfKind($kind):
  .deps | depsFilePathsOfKind($kind);

def ruleDepGlobEntries:
  .deps | depGlobEntries;

def ruleDepGlobDirsWithPredicate($predicate):
  .deps | depsGlobDirsWithPredicate($predicate);

def ruleDepGlobPredicates:
  .deps | depsGlobPredicates;

def ruleHasDepFile($path):
  [ ruleDepFilePaths | select(pathMatches($path)) ] | length > 0;

def ruleHasDepFileOrMatchingGlob($path; $dir; $predicate):
  ruleHasDepFile($path)
  or any(ruleDepGlobEntries;
         .dir == $dir and .predicate == $predicate);

def rulePackageDependencyReport($dir; $library; $metadata):
  ($dir + "/" + $library) as $stem
  | { reader: $metadata,
      required_interface:
        ruleHasDepFileOrMatchingGlob($stem + ".cmi"; $dir; "*.cmi"),
      required_archive:
        ruleHasDepFileOrMatchingGlob($stem + ".cma"; $dir; "*.cma"),
      required_metadata: ruleHasDepFile($dir + "/" + $metadata) };

def ruleSiblingLibraryDependencyReport($dir; $library):
  ($dir + "/" + $library) as $stem
  | { unrelated_interface:
        ruleHasDepFileOrMatchingGlob($stem + ".cmi"; $dir; "*.cmi"),
      unrelated_archive:
        ruleHasDepFileOrMatchingGlob($stem + ".cma"; $dir; "*.cma") };

def ruleActionNodes:
  .action | .. | arrays | select(length > 0 and (.[0] | type) == "string");

def ruleActionsNamed($name):
  ruleActionNodes | select(.[0] == $name);

def ruleActionRunArgv:
  ruleActionsNamed("run") | .[1:];

def argListContainsSequence($seq):
  . as $args
  | ($seq | length) as $n
  | if $n == 0 then false
    elif ($args | length) < $n then false
    else [ range(0; ($args | length) - $n + 1) as $i
         | $args[$i:($i + $n)] == $seq
         ] | any
    end;

def argListHasSuffix($suffix):
  . as $args
  | ($suffix | length) as $n
  | if $n == 0 then false
    elif ($args | length) < $n then false
    else $args[(-$n):] == $suffix
    end;

def ruleHasRunArg($arg):
  [ ruleActionRunArgv | index($arg) != null ] | any;

def ruleHasRunContaining($seq):
  [ ruleActionRunArgv | argListContainsSequence($seq) ] | any;

def ruleHasRunSuffix($suffix):
  [ ruleActionRunArgv | argListHasSuffix($suffix) ] | any;

def ruleActionFlagValues($flag):
  ruleActionRunArgv as $args
  | ($args | length) as $n
  | if $n < 2
    then empty
    else range(0; $n - 1) | select($args[.] == $flag) | $args[. + 1]
    end;

def ruleHasCopy($src; $dst):
  [ ruleActionsNamed("copy") | select(.[1] == $src and .[2] == $dst) ]
  | length > 0;

def basename: split("/") | last;

def progMatching($m):
    processes
  | select(.args | .prog | contains($m))
  | .args
  | {prog : (.prog | basename), process_args, target_files, target_dirs}
  | del(..|nulls);

def progMatchingFilter(f):
    processes
  | select(.args | .prog | basename | f)
  | .args
  | {prog : (.prog | basename), process_args, target_files, target_dirs}
  | del(..|nulls);

def slowestCommands($n):
  [.[] | select(type == "object" and .args.commands != null)
       | .args.test as $test | .args.commands[] | {test: $test} + .]
  | sort_by(-.real)
  | .[:$n];

def rocqArg:
    sub(".*/coq/theories"; "coq/theories")
  | sub(".*/rocq-runtime/"; "rocq-runtime/")
  | sub(".*/coq/"; "coq/")
  | sub(".*/coq-core"; "coq-core");

def rocqFlags:
    processes
  | select(.args.prog | basename | (contains("rocq") or contains("coq")))
  | {name: (.args.prog | basename), args: (.args.process_args | map(rocqArg))};

def coqcCoqdepFlags:
    processes
  | select(.args.process_args[0] | IN("compile", "dep"))
  | {name: .args.prog | basename, args: (.args.process_args | map(rocqArg))};

def coqdocFlags:
    processes
  | select((.args.prog | basename | (contains("rocq") or contains("coq"))) and .args.process_args[0] == "doc")
  | .args.process_args[1:]
  | .[]
  | rocqArg;

def merlinEntry($module_name):
  .[] | select(.module_name == $module_name);

def merlinBuildPath:
  "_build/\(.source_path)";

def merlinPathSummary:
  { module_name, source_path: merlinBuildPath };

def merlinPathLine:
  "\(.module_name): \(merlinBuildPath)";

def merlinConfigItems:
  .config[];

def merlinConfigItemsNamed($names):
  .config[] | select(.[0] as $name | $names | index($name));

def merlinJsonEntry:
  merlinPathLine,
  (merlinConfigItems | @json);

def merlinJsonEntryWithConfigNames($names):
  merlinPathLine,
  (merlinConfigItemsNamed($names) | @json);

def merlinUnitName:
  first(.config[] | select(.[0] == "UNIT_NAME") | .[1]);

def merlinUnitNameSummary:
  merlinPathSummary + { unit_name: merlinUnitName };

def merlinConfigSummary($names):
  merlinPathSummary + { config: [merlinConfigItemsNamed($names)] };

def cacheMetadataForPath($path):
  select(.files[].path == $path);

def cacheMetadataWithPathPrefix($prefix):
  select(.files[].path | startswith($prefix));

def sortCacheMetadataByFirstPath:
  sort_by(.files[0].path);

def redactedActionTraces:
  [ .[]
  | select(.cat != "config" and .args.digest != null)
  | .ts |= 0
  | .args.digest
  |= "REDACTED"
  ] | sort_by(.name) | .[];

def buildEvents:
    select(
      .cat == "build"
      and (.name | IN("build-start", "build-restart", "build-finish")))
  | { args, name }
  | if .args.restart_duration? != null
    then .args.restart_duration |= type
    else .
    end
  | if .args.process_times? != null
    then .args.process_times |= keys
    else .
    end
  | if .args.memo? != null
    then .args.memo |= with_entries(.value |= keys)
    else .
    end
  | if .args.rules? != null
    then .args.rules |= keys
    else .
    end
  | if .args.rusage? != null
    then .args.rusage |= keys
    else .
    end;

def normalizeBuildRestartEvents:
  def flush:
    if .pending == null
    then .out
    else
      .out + [
        {
          args: {
            run_id: .pending.run_id,
            reasons: (.pending.reasons | sort)
          },
          name: "build-restart"
        }
      ]
    end;
  reduce .[] as $event
    ({ out: [], pending: null };
     if $event.name == "build-restart"
     then
       if .pending == null or .pending.run_id == $event.args.run_id
       then
         .pending = {
           run_id: $event.args.run_id,
           reasons: ((.pending.reasons // []) + $event.args.reasons)
         }
       else
         .out = (flush)
         | .pending = {
             run_id: $event.args.run_id,
             reasons: $event.args.reasons
           }
       end
     else
       .out = (flush)
       | .pending = null
       | .out += [ $event ]
     end)
  | flush
  | .[];

def runnerEvent:
  { cat
  , name
  , args:
      ({ name: .args.name }
       + (if .args.action_runner? then { action_runner: .args.action_runner } else {} end)
       + (if .args.pid? then { pid: (.args.pid | type) } else {} end))
  };

def runnerEventRank:
  if .name == "runner-spawn" then 0
  elif .name == "runner-connection-start" then 1
  elif .name == "runner-connection-established" then 2
  elif .name == "runner-connected" then 3
  elif .name == "runner-request-sent" then 4
  elif .name == "runner-cancel-request-sent" then 5
  elif .name == "runner-cancel-start" then 6
  elif .name == "runner-disconnected" then 7
  else 9
  end;

def runnerEvents:
  [ .[]
  | select(.cat == "action" and (.name | startswith("runner-")))
  | runnerEvent
  ] | sort_by(runnerEventRank, .name, .args.name, (.args.action_runner // ""));

def runnerRequestEvents:
  [ runnerEvents[]
  | select(.name == "runner-request-sent")
  ];

def processStartEvents:
  .[] | select(.cat == "process" and .name == "start");

def processHasArg($arg):
  (.args.process_args // []) | index($arg);

def processUsesPreprocessor:
  processHasArg("-pp") or processHasArg("-ppx");

def ocamldepActionRunnerStartCount:
  [ processStartEvents
  | select((.args.prog | contains("ocamldep")) and .args.action_runner?)
  ] | length;

def ocamldepPreprocessorRunnerMatchesStrict($runner_name):
  [ processStartEvents
  | select((.args.prog | contains("ocamldep")) and processUsesPreprocessor)
  ] | length > 0 and all(.[];
    (.args.action_runner == $runner_name) == (processHasArg("-strict") != null));

def runnerSpawnEvents:
  [ runnerEvents[]
  | select(.name == "runner-spawn")
  ];

def runnerEventCount($name):
  [ .[]
  | select(.cat == "action" and .name == $name)
  ] | length;

def actionRunnerTraceEventRank:
  if .cat == "action" then runnerEventRank
  elif .cat == "process" and .name == "start" then 10
  elif .cat == "process" and .name == "finish" then 11
  else 12
  end;

def actionRunnerTraceEvents($runner_name):
  [ .[]
  | select(.args.action_runner? == $runner_name)
  | select(
      (.cat == "action" and (.name | startswith("runner-")))
      or (.cat == "process" and (.name == "start" or .name == "finish")))
  | if .cat == "action" then
      runnerEvent
    else
      { cat
      , name
      , args:
          ({ action_runner: .args.action_runner
           , action_runner_pid: (.args.action_runner_pid | type)
           , prog: (.args.prog | basename)
           }
           + (if .name == "finish" then { exit: .args.exit } else {} end))
      }
    end
  ] | sort_by(actionRunnerTraceEventRank, .cat, .name, (.args.prog // ""));

def lastRunnerSpawnPid:
  [ .[]
  | select(.cat == "action" and .name == "runner-spawn")
  | .args.pid
  ] | last;

def writeFileCountBySuffix($suffix):
  [ .[]
  | select(
      .cat == "action"
      and .name == "write-file"
      and (.args.file | endswith($suffix)))
  ] | length;

def cacheEvent($path):
  select(.cat == "cache") | .args | select(.path == $path);

def cacheMisses:
  select(.cat == "cache") | select(.name == "workspace_local_miss" or .name == "miss");

def cacheMissesMatching($path):
    [ .[] | cacheMisses ]
  | map(select((.args.target // .args.head) | test($path)))
  | sort_by(.args.target // .args.head)
  | .[] | {name, target: (.args.target // .args.head), reason: .args.reason};

def cacheHits:
  select(.cat == "cache" and .name == "hit");

def cacheHitsMatching($path):
    [ .[] | cacheHits ]
  | map(select((.args.target // .args.head) | test($path)))
  | sort_by(.args.target // .args.head)
  | .[] | {name, target: (.args.target // .args.head)};

def fsUpdateWithPath($path):
    select(.name == "fs_update")
  | .args
  | select(.path == $path);

def censorDigestDir:
  .args.dir |= (if . then sub("[0-9a-f]{32}"; "$DIGEST") else . end);

def censorActionTargets:
  if has("target_files") then
    .target_files |= map(
      if test("\\.actions[/\\\\][^/\\\\]+[/\\\\][0-9a-f]{32}$") then
        sub("(?<sep>[/\\\\])[0-9a-f]{32}$"; "\(.sep)$ACTION")
      else . end)
  else . end;
