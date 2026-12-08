#!/usr/bin/env bash
set -eu

repo=$(cd "$(dirname "$0")/.." && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export PATH="$scratch:$PATH"

cat >"$scratch/emacsclient" <<'CLIENT'
#!/usr/bin/env bash
case "$2" in
    "(meta-agent-shell-whoami "*)
        printf '"Test sender"\n'
        ;;
    "(meta-agent-shell-send-to-session "*|"(meta-agent-shell-ask-session "*)
        case "$TEST_RESULT" in
            connection-error)
                echo "emacsclient: can't connect to server socket" >&2
                exit 7
                ;;
            *) printf '%s\n' "$TEST_RESULT" ;;
        esac
        ;;
    *) exit 99 ;;
esac
CLIENT
chmod +x "$scratch/emacsclient"

check() {
    local command=$1 result=$2 expected_status=$3 expected_text=$4
    local status=0
    TEST_RESULT="$result" "$repo/bin/agent-shell-$command" "Test target" "Probe" \
        >"$scratch/stdout" 2>"$scratch/stderr" || status=$?
    if [ "$status" -ne "$expected_status" ]; then
        echo "$command / $result: expected status $expected_status, got $status" >&2
        exit 1
    fi
    if [ "$expected_status" -eq 0 ]; then
        grep -Fx "$expected_text" "$scratch/stdout"
        test ! -s "$scratch/stderr"
    else
        test ! -s "$scratch/stdout"
        grep -F "$expected_text" "$scratch/stderr"
    fi
}

for command in send ask; do
    # The identity call succeeds, so this also exercises failure on ask's
    # second emacsclient call.
    check "$command" connection-error 7 "can't connect to server socket"
    check "$command" nil 1 "not found or not an agent-shell buffer"
    check "$command" unexpected 1 "Unexpected emacsclient result"
done

check send t 0 "Message sent to Test target"
check ask t 0 "Question sent to Test target"
echo "Message CLI regression tests passed"
