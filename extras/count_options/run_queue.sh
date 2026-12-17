#!/bin/bash
# Works through a queue file one job at a time, so fits run while no one is
# watching. Each queue line: <job_id> <command ...>; lines starting # are skipped.
# A job runs if its status file (status/<job_id>.status) is missing or says
# "queued". The queue is re-read after every job, so lines can be appended while
# it runs; with nothing queued it waits, and exits only once RUN_DIR/STOP exists. Status files: first line queued | running | done | failed, then times.
#
# Start detached, from the project root:
#   nohup caffeinate -i bash extras/count_options/run_queue.sh \
#     outputs/model_comparison/20261126/runs > outputs/model_comparison/20261126/runs/runner.log 2>&1 &
cd "$(dirname "$0")/../.." || exit 1
RUN_DIR="$1"
QUEUE="$RUN_DIR/queue.txt"
mkdir -p "$RUN_DIR/status" "$RUN_DIR/logs"
echo "runner $$ started $(date '+%F %T')"
while true; do
  job=""
  while IFS= read -r line; do
    [[ -z "$line" || "$line" == \#* ]] && continue
    id="${line%% *}"
    st=$(head -1 "$RUN_DIR/status/$id.status" 2>/dev/null)
    if [[ -z "$st" || "$st" == queued* ]]; then job="$line"; break; fi
  done < "$QUEUE"
  if [[ -z "$job" ]]; then
    # nothing queued: wait for more lines, unless told to stop
    [[ -f "$RUN_DIR/STOP" ]] && break
    sleep 30
    continue
  fi
  id="${job%% *}"
  cmd="${job#* }"
  start=$(date '+%F %T')
  printf 'running\nstart %s\ncommand %s\n' "$start" "$cmd" > "$RUN_DIR/status/$id.status"
  echo "$(date '+%F %T') start $id: $cmd"
  bash -c "$cmd" > "$RUN_DIR/logs/$id.log" 2>&1
  rc=$?
  end=$(date '+%F %T')
  if [[ $rc -eq 0 ]]; then state=done; else state=failed; fi
  printf '%s\nstart %s\nend %s\nexit %s\ncommand %s\n' "$state" "$start" "$end" "$rc" "$cmd" > "$RUN_DIR/status/$id.status"
  echo "$(date '+%F %T') $state $id (exit $rc)"
done
echo "runner $$ stopped $(date '+%F %T')"
