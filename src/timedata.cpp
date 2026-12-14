// Copyright (c) 2014-2016 The Bitcoin Core developers
// Distributed under the MIT software license, see the accompanying
// file COPYING or http://www.opensource.org/licenses/mit-license.php.

#if defined(HAVE_CONFIG_H)
#include "config/bitcoin-config.h"
#endif

#include "timedata.h"

#include "netaddress.h"
#include "sync.h"
#include "ui_interface.h"
#include "util.h"
#include "utilstrencodings.h"
#include "warnings.h"

static CCriticalSection cs_nTimeOffset;
static int64_t nTimeOffset = 0;

/**
 * State for the peer time-offset calculation, kept at file scope (rather
 * than as function-local statics) so that TestOnlyResetTimeData() can
 * reset it for unit tests, as upstream does with its TimeOffsets class.
 * The median filter starts with a single 0 sample, as before.
 */
#define BITCOIN_TIMEDATA_MAX_SAMPLES 200
static std::set<CNetAddr> g_sources;
static CMedianFilter<int64_t> g_time_offsets(BITCOIN_TIMEDATA_MAX_SAMPLES, 0);

/** Whether the time-adjustment warning is currently active. */
static bool g_time_warning_active = false;

/** Time (GetTime()) the GUI time warning was last shown, for throttling. */
static int64_t g_last_time_warning = 0;

/** Minimum interval between GUI time-warning message boxes (upstream: 60 minutes). */
static const int64_t TIME_WARNING_GUI_INTERVAL = 60 * 60;

void TestOnlyResetTimeData()
{
    LOCK(cs_nTimeOffset);
    nTimeOffset = 0;
    g_sources.clear();
    g_time_offsets = CMedianFilter<int64_t>(BITCOIN_TIMEDATA_MAX_SAMPLES, 0);
    if (g_time_warning_active) {
        SetMiscWarning("");
        g_time_warning_active = false;
    }
    g_last_time_warning = 0;
}

/**
 * "Never go to sea with two chronometers; take one or three."
 * Our three time sources are:
 *  - System clock
 *  - Median of other nodes clocks
 *  - The user (asking the user to fix the system clock if the first two disagree)
 */
int64_t GetTimeOffset()
{
    LOCK(cs_nTimeOffset);
    return nTimeOffset;
}

int64_t GetAdjustedTime()
{
    return GetTime() + GetTimeOffset();
}

void AddTimeData(const CNetAddr& ip, int64_t nOffsetSample)
{
    LOCK(cs_nTimeOffset);
    // Ignore duplicates
    if (g_sources.size() == BITCOIN_TIMEDATA_MAX_SAMPLES)
        return;
    if (!g_sources.insert(ip).second)
        return;

    // Add data
    g_time_offsets.input(nOffsetSample);
    LogPrint("net","added time data, samples %d, offset %+d (%+d minutes)\n", g_time_offsets.size(), nOffsetSample, nOffsetSample/60);

    // There is a known issue here (see issue #4521):
    //
    // - The structure g_time_offsets contains up to 200 elements, after which
    // any new element added to it will not increase its size, replacing the
    // oldest element.
    //
    // - The condition to update nTimeOffset includes checking whether the
    // number of elements in g_time_offsets is odd, which will never happen after
    // there are 200 elements.
    //
    // But in this case the 'bug' is protective against some attacks, and may
    // actually explain why we've never seen attacks which manipulate the
    // clock offset.
    //
    // So we should hold off on fixing this and clean it up as part of
    // a timing cleanup that strengthens it in a number of other ways.
    //
    if (g_time_offsets.size() >= 5 && g_time_offsets.size() % 2 == 1)
    {
        int64_t nMedian = g_time_offsets.median();
        std::vector<int64_t> vSorted = g_time_offsets.sorted();
        // Only let other nodes change our time by so much
        int64_t max_adjustment = std::max<int64_t>(0, GetArg("-maxtimeadjustment", DEFAULT_MAX_TIME_ADJUSTMENT));
        if (nMedian >= -max_adjustment && nMedian <= max_adjustment) {
            nTimeOffset = nMedian;
        }
        else
        {
            nTimeOffset = 0;
        }

        // Time-adjustment warning, backported from Bitcoin Core #28956:
        // warn whenever the median peer offset is further than
        // DEFAULT_TIME_WARNING_THRESHOLD (10 minutes) from the local clock,
        // and clear the warning as soon as the clock is back in sync. The
        // old code only warned once, and only when the offset exceeded the
        // (70 minute) maximum adjustment and no peer was within 5 minutes
        // of the local clock, so a clock that was e.g. 30 minutes off
        // never produced any warning at all.
        const bool fOutOfSync = (nMedian > DEFAULT_TIME_WARNING_THRESHOLD ||
                                 nMedian < -DEFAULT_TIME_WARNING_THRESHOLD);
        if (fOutOfSync) {
            const std::string strMessage = strprintf(_("Please check that your computer's date and time are correct! If your clock is wrong, %s will not work properly."), _(PACKAGE_NAME));
            LogPrintf("Warning: %s (median peer time offset %+d seconds)\n", strMessage, nMedian);
            SetMiscWarning(strMessage);
            g_time_warning_active = true;
            // Warn in the GUI at most once per hour while out of sync.
            const int64_t nNow = GetTime();
            if (nNow - g_last_time_warning >= TIME_WARNING_GUI_INTERVAL) {
                g_last_time_warning = nNow;
                uiInterface.ThreadSafeMessageBox(strMessage, "", CClientUIInterface::MSG_WARNING);
            }
        } else if (g_time_warning_active) {
            LogPrint("net", "peer time offset back within %d minutes, clearing time warning\n", DEFAULT_TIME_WARNING_THRESHOLD / 60);
            SetMiscWarning("");
            g_time_warning_active = false;
        }

        for (int64_t n : vSorted) {
            LogPrint("net", "%+d  ", n);
        }

        LogPrint("net", "|  ");

        LogPrint("net", "nTimeOffset = %+d  (%+d minutes)\n", nTimeOffset, nTimeOffset/60);
    }
}
