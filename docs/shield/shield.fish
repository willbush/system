#!/usr/bin/env nix-shell
#! nix-shell -i fish -p fish android-tools

# Applies or reverts the Shield TV tweaks in disabled.txt and settings.txt
# over network ADB. See readme.md.
#
#   shield.fish status <host>    show how the Shield differs from the lists
#   shield.fish apply <host>     disable the listed packages, write the settings
#   shield.fish restore <host>   enable them again, write the stock settings
#
# The host can also come from SHIELD_HOST. The port defaults to 5555.
# Every action ends with the status report, read fresh from the Shield.

set -g action $argv[1]
set -g host $argv[2]
test -n "$host"; or set host $SHIELD_HOST

if not contains -- "$action" status apply restore; or test -z "$host"
    echo "usage: shield.fish <status|apply|restore> <host[:port]>" >&2
    exit 2
end
string match -q '*:*' $host; or set host $host:5555

adb connect $host >/dev/null 2>&1
# A fresh connection reports "authorizing" for a moment, so give it a few tries.
set -l state
for try in (seq 10)
    set state (adb -s $host get-state 2>&1)
    test "$state" = device; and break
    sleep 1
end
if test "$state" != device
    echo "can't reach $host over ADB: $state" >&2
    echo "Check Network debugging is on, and accept the prompt on the TV." >&2
    exit 1
end

# Runs a command on the Shield.
function shield
    adb -s $host shell $argv
end

# A package line starts with the package name. Comments and blanks don't match.
set -l dir (status dirname)
set -g listed (string match -r '^[\w.]+' <$dir/disabled.txt)
# A settings line reads: namespace key value stock
set -g settings (string match -r '^\w.*' <$dir/settings.txt)

# Asks the Shield what is disabled, then sorts the listed packages into
# on (still enabled), off (disabled) and missing (not installed).
function read_state
    set -g installed (shield pm list packages | string replace package: '')
    set -g disabled (shield pm list packages -d | string replace package: '')
    set -g on
    set -g off
    set -g missing
    for p in $listed
        if not contains $p $installed
            set -a missing $p
        else if contains $p $disabled
            set -a off $p
        else
            set -a on $p
        end
    end
end

# True when $pkg is the only launcher, so disabling it would leave no Home
# screen. The settings app's fallback Home doesn't count.
function is_only_launcher -a pkg
    set -l query cmd package query-activities --brief -a android.intent.action.MAIN -c android.intent.category.HOME
    set -l launchers (shield $query | string match -rg '^\s+([\w.]+)/' | string match -v com.android.tv.settings)
    contains $pkg $launchers; and test (count $launchers) -eq 1
end

read_state

switch $action
    case apply
        for p in $on
            if is_only_launcher $p
                echo "skipping $p: it is the only launcher installed"
            else
                shield pm disable-user --user 0 $p
            end
        end
    case restore
        for p in $off
            shield pm enable $p
        end
end

for line in $settings
    set -l field (string split -n ' ' $line)
    switch $action
        case apply
            shield settings put $field[1] $field[2] $field[3]
        case restore
            shield settings put $field[1] $field[2] $field[4]
    end
end

# The report. After apply or restore this is what shows whether it took.
read_state

echo "Packages: "(count $listed)" listed, "(count $off)" disabled, "(count $on)" enabled, "(count $missing)" not installed"
for p in $on
    echo "  enabled        $p"
end
for p in $missing
    echo "  not installed  $p"
end
for p in $disabled
    contains $p $listed; or echo "  disabled on the Shield but not listed  $p"
end

echo "Settings:"
for line in $settings
    set -l field (string split -n ' ' $line)
    set -l current (shield settings get $field[1] $field[2])
    echo "  $field[1] $field[2] = $current (list $field[3], stock $field[4])"
end

# Fail when the Shield did not end up where the action meant to put it.
if test $action = apply; and test (count $on) -gt 0
    exit 1
end
if test $action = restore; and test (count $off) -gt 0
    exit 1
end
