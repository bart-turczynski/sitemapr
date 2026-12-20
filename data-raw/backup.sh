#!/bin/sh
# Take a durable copy of this repository: a verified bundle, then the mirror.
#
#     sh data-raw/backup.sh                 # bundle, mirror
#     sh data-raw/backup.sh <bundle-path>   # write the bundle somewhere specific
#
# Issues live in GitLab Issues (fp is a read-only archive since 2026-12-20), so
# a copy of the git repository carries no tracker. Until 2026-12-20 this script
# also refreshed, committed and published an fp snapshot first.
#
# NO NETWORK REQUIRED. The `backup` remote is a local path
# (~/Projects/_backups/sitemapr.git) and the bundle is a local file, so a full
# backup succeeds while every forge is unreachable, which is precisely when
# having a copy matters most.
set -eu

MIRROR_REMOTE="backup"

bundle_path=""

for arg in "$@"; do
	case "$arg" in
	-*)
		echo "unknown option: $arg" >&2
		exit 2
		;;
	*) bundle_path="$arg" ;;
	esac
done

if [ ! -d .git ]; then
	echo "no .git here; run this from the repository root" >&2
	exit 1
fi

# ----------------------------------------------------------------- 1. bundle

if [ -z "$bundle_path" ]; then
	stamp=$(date +%Y%m%d-%H%M%S)
	bundle_dir="$HOME/Projects/_backups"
	bundle_path="$bundle_dir/sitemapr-$stamp.bundle"
fi

mkdir -p "$(dirname "$bundle_path")"

echo "==> writing $bundle_path"
git bundle create "$bundle_path" --all

# A bundle that does not verify is not a backup. Checking now means the failure
# surfaces here rather than on the machine that needs to restore from it.
echo "==> verifying the bundle"
git bundle verify "$bundle_path" >/dev/null

echo "wrote $bundle_path ($(wc -c <"$bundle_path" | tr -d ' ') bytes)"

# ----------------------------------------------------------------- 2. mirror
#
# The bundle is written FIRST, and deliberately. On the first real run of this
# script the mirror push failed and `set -e` killed the script before the bundle
# step, so a backup run that reported an error produced no archive at all --
# the one outcome a backup must never have. The local, network-free half now
# completes before anything that can fail remotely is attempted, and a mirror
# failure is reported at the end instead of aborting.
#
# --mirror makes the remote match this repository exactly, which means a ref
# deleted here is deleted there on the next run. That is the intended meaning of
# a mirror and what docs/repo-hygiene.md has always described, but it also means
# the mirror alone is not an archive: it cannot recover a branch deleted before
# the last run. The bundle above is the archive half.

mirror_failed=0

if git remote get-url "$MIRROR_REMOTE" >/dev/null 2>&1; then
	echo "==> mirroring to $MIRROR_REMOTE ($(git remote get-url "$MIRROR_REMOTE"))"
	# --no-verify skips every pre-push hook, on purpose and on this push
	# only. Gating a backup on a green tree is backwards: a broken tree is
	# exactly when the copy matters, and a lint failure must never be able to
	# stop one. fleet-ci's gate already skips a push to a local path, as the
	# mirror's is, but pre-commit's own pre-push hooks (codespell, the
	# citation and NEWS checks) can still refuse it: under pre-commit's
	# migration mode the skip ends only the gate (design/ci.md), and a clone
	# with pre-commit's hook alone runs them all. Those hooks may also fetch
	# their environments over the network, which the NO NETWORK REQUIRED
	# promise above rules out.
	git push --mirror --no-verify "$MIRROR_REMOTE" || mirror_failed=1
else
	echo "==> no '$MIRROR_REMOTE' remote configured, skipping the mirror" >&2
fi

if [ "$mirror_failed" -eq 1 ]; then
	echo >&2
	echo "MIRROR FAILED." >&2
	echo "The bundle above is complete and verified, so the repository is" >&2
	echo "backed up; only the mirror needs attention." >&2
	exit 1
fi

echo "backed up: $bundle_path"
