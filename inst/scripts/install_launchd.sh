#!/bin/bash
# =============================================================================
# Install SISCORAR launchd agents
#
# - com.siscorar.daily-update: daily GRIB updates (6:00 AM)
# - com.siscorar.tide-tables:  tide table PDFs saved into data-raw/tabuas/
#                              (on save, plus Mondays 7:00 AM)
#
# Run from the rsiscorar package directory.
# =============================================================================

set -e

echo "SISCORAR - launchd Installation"
echo "==============================="
echo

# Create LaunchAgents directory if needed
mkdir -p "${HOME}/Library/LaunchAgents"

install_agent() {
    local label="$1"
    local log_file="$2"
    local plist_source="inst/launchd/${label}.plist"
    local plist_dest="${HOME}/Library/LaunchAgents/${label}.plist"

    # Check we're in the right directory
    if [ ! -f "${plist_source}" ]; then
        echo "Error: Cannot find ${plist_source}"
        echo "Please run this script from the rsiscorar package directory."
        exit 1
    fi

    # Unload existing agent if present
    if launchctl list | grep -q "${label}"; then
        echo "Unloading existing agent ${label}..."
        launchctl unload "${plist_dest}" 2>/dev/null || true
    fi

    # Copy plist to LaunchAgents
    echo "Installing plist to ${plist_dest}..."
    cp "${plist_source}" "${plist_dest}"

    # Ensure log directory exists
    mkdir -p "$(dirname "${log_file}")"

    # Load the agent
    echo "Loading launchd agent ${label}..."
    launchctl load "${plist_dest}"

    # Verify installation
    if launchctl list | grep -q "${label}"; then
        echo "  [OK] ${label} is loaded"
    else
        echo "  [WARN] ${label} may not be loaded correctly"
    fi
    echo
}

DAILY_LOG="${HOME}/Library/Logs/siscorar-daily-update.log"
TIDES_LOG="${HOME}/Library/Logs/siscorar-tide-tables.log"

# The tide tables agent watches this folder; it must exist
mkdir -p data-raw/tabuas

install_agent "com.siscorar.daily-update" "${DAILY_LOG}"
install_agent "com.siscorar.tide-tables" "${TIDES_LOG}"

echo "Installation complete!"
echo
echo "The daily update will run at 6:00 AM each day."
echo "If the computer is asleep at that time, it will run when woken."
echo "Tide tables are processed when a PDF is saved into data-raw/tabuas/,"
echo "and every Monday at 7:00 AM."
echo
echo "Useful commands:"
echo "  View logs:      tail -f ${DAILY_LOG}"
echo "                  tail -f ${TIDES_LOG}"
echo "  Run now:        launchctl start com.siscorar.daily-update"
echo "                  launchctl start com.siscorar.tide-tables"
echo "  Check status:   launchctl list | grep siscorar"
echo "  Uninstall:      launchctl unload ~/Library/LaunchAgents/<label>.plist && rm ~/Library/LaunchAgents/<label>.plist"
echo
