#!/bin/sh
# Run a command and log memory use to stdout while it runs.
#
#   sh test/ci/mem-sample.sh -- command args...
#
# Every MEM_SAMPLE_INTERVAL seconds (default 15) one line is printed:
#   memsample +<elapsed>s cgroup=<used>/<limit> MB top_rss=<MB> total_rss=<MB> n=<procs>
# cgroup is the memory of the cgroup this shell runs in (v2 memory.current/max, else
# v1 usage_in_bytes/limit_in_bytes); it is left out when there is none (macOS,
# Windows). top_rss / total_rss / n cover processes whose command line contains
# runtime or runtime.dll followed by an option (the dotcl runtime; MEM_SAMPLE_PATTERN
# overrides, an ERE). The processes are only read, never signalled.
# When the command ends, one "memsample max" line gives the peaks. The exit status
# is the command's.
set -u
[ "${1:-}" = "--" ] && shift
interval=${MEM_SAMPLE_INTERVAL:-15}
pat=${MEM_SAMPLE_PATTERN:-(^| |/)runtime(\.dll)? --}
tmp=$(mktemp "${TMPDIR:-/tmp}/memsample.XXXXXX") || exec "$@"

mb() { awk -v b="$1" 'BEGIN { if (b ~ /^[0-9]+$/) printf "%d", b / 1048576; else printf "%s", b }'; }

cgroup_read() {
	cg=""
	if [ -r /sys/fs/cgroup/memory.current ]; then
		cur=$(cat /sys/fs/cgroup/memory.current 2>/dev/null)
		max=$(cat /sys/fs/cgroup/memory.max 2>/dev/null)
	elif [ -r /sys/fs/cgroup/memory/memory.usage_in_bytes ]; then
		cur=$(cat /sys/fs/cgroup/memory/memory.usage_in_bytes 2>/dev/null)
		max=$(cat /sys/fs/cgroup/memory/memory.limit_in_bytes 2>/dev/null)
	else
		return 0
	fi
	case "$cur" in ''|*[!0-9]*) return 0 ;; esac
	case "$max" in ''|*[!0-9]*) max=max ;; esac
	# A v1 "no limit" is a huge number; show it as max.
	[ "$max" != max ] && [ ${#max} -gt 15 ] && max=max
	curmb=$(mb "$cur")
	maxmb=$(mb "$max")
	cg="$curmb/$maxmb"
}

snap() {
	cgroup_read
	# rss in KB, then the command line
	set -- $(ps -axo rss=,command= 2>/dev/null | awk -v p="$pat" '$0 ~ p && !/ps -axo/ { n++; t += $1; if ($1 > m) m = $1 } END { printf "%d %d %d", m + 0, t + 0, n + 0 }')
	top=$(( ${1:-0} / 1024 )); total=$(( ${2:-0} / 1024 )); n=${3:-0}
	el=$(( $(date +%s) - start ))
	if [ -n "$cg" ]; then
		echo "memsample +${el}s cgroup=${cg} MB top_rss=${top} total_rss=${total} n=${n}"
		echo "${cg%%/*} $top $total" >> "$tmp"
	else
		echo "memsample +${el}s top_rss=${top} MB total_rss=${total} n=${n}"
		echo "- $top $total" >> "$tmp"
	fi
}

start=$(date +%s)
(
	while :; do
		snap
		sleep "$interval"
	done
) &
spid=$!

"$@"
rc=$?

kill "$spid" 2>/dev/null
wait "$spid" 2>/dev/null
snap
awk -v rc="$rc" 'NR > 0 { if ($1 != "-" && $1 + 0 > c) c = $1 + 0; if ($2 > t) t = $2; if ($3 > s) s = $3; k++ }
	END { printf "memsample max: samples=%d cgroup=%s MB top_rss=%d MB total_rss=%d MB (command exit %d)\n", k, (c ? c : "n/a"), t, s, rc }' "$tmp"
rm -f "$tmp"
exit "$rc"
