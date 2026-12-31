// Copyright (c) 2011-2015 The Bitcoin Core developers
// Distributed under the MIT software license, see the accompanying
// file COPYING or http://www.opensource.org/licenses/mit-license.php.
//
#include "timedata.h"
#include "netaddress.h"
#include "test/test_bitcoin.h"
#include "warnings.h"

#include <boost/test/unit_test.hpp>

#include <netinet/in.h>
#include <string>

/** Feed nCount time-offset samples from distinct peer IPs, starting at peer nFirstPeer. */
static void AddPeerOffsets(int64_t nOffset, int nCount, int nFirstPeer = 0)
{
    for (int i = 0; i < nCount; i++) {
        in_addr ipv4Addr;
        ipv4Addr.s_addr = 0x0A000001 + nFirstPeer + i;
        AddTimeData(CNetAddr(ipv4Addr), nOffset);
    }
}

static bool HasTimeWarning()
{
    return GetWarnings("statusbar").find("date and time") != std::string::npos;
}

BOOST_FIXTURE_TEST_SUITE(timedata_tests, BasicTestingSetup)

BOOST_AUTO_TEST_CASE(util_MedianFilter)
{
    CMedianFilter<int> filter(5, 15);

    BOOST_CHECK_EQUAL(filter.median(), 15);

    filter.input(20); // [15 20]
    BOOST_CHECK_EQUAL(filter.median(), 17);

    filter.input(30); // [15 20 30]
    BOOST_CHECK_EQUAL(filter.median(), 20);

    filter.input(3); // [3 15 20 30]
    BOOST_CHECK_EQUAL(filter.median(), 17);

    filter.input(7); // [3 7 15 20 30]
    BOOST_CHECK_EQUAL(filter.median(), 15);

    filter.input(18); // [3 7 18 20 30]
    BOOST_CHECK_EQUAL(filter.median(), 18);

    filter.input(0); // [0 3 7 18 30]
    BOOST_CHECK_EQUAL(filter.median(), 7);
}

BOOST_AUTO_TEST_CASE(timedata_warning_when_clock_off)
{
    TestOnlyResetTimeData();

    // Six peers report a clock 60 minutes ahead: the median offset
    // (3600s) exceeds the 10 minute warning threshold, so the node
    // must warn that its clock may be wrong.
    AddPeerOffsets(3600, 6);
    BOOST_CHECK_EQUAL(GetTimeOffset(), 3600);
    BOOST_CHECK(HasTimeWarning());
    // The warning is also surfaced over RPC, so monitoring can see it.
    BOOST_CHECK(GetWarnings("rpc").find("date and time") != std::string::npos);

    // Peers reporting no offset bring the median back to 0: the
    // warning must clear again instead of sticking until restart.
    AddPeerOffsets(0, 6, 100);
    BOOST_CHECK_EQUAL(GetTimeOffset(), 0);
    BOOST_CHECK(!HasTimeWarning());

    TestOnlyResetTimeData();
}

BOOST_AUTO_TEST_CASE(timedata_no_warning_for_small_offset)
{
    TestOnlyResetTimeData();

    // A 5 minute median offset is within the 10 minute threshold:
    // no warning, but the offset is still tracked.
    AddPeerOffsets(300, 6);
    BOOST_CHECK_EQUAL(GetTimeOffset(), 300);
    BOOST_CHECK(!HasTimeWarning());

    TestOnlyResetTimeData();
}

BOOST_AUTO_TEST_CASE(timedata_reset_clears_state)
{
    TestOnlyResetTimeData();

    AddPeerOffsets(3600, 6);
    BOOST_CHECK(HasTimeWarning());

    TestOnlyResetTimeData();
    BOOST_CHECK_EQUAL(GetTimeOffset(), 0);
    BOOST_CHECK(!HasTimeWarning());

    // After a reset the same peers are accepted again (the dedup set
    // was cleared) and the warning is raised again.
    AddPeerOffsets(3600, 6);
    BOOST_CHECK(HasTimeWarning());

    TestOnlyResetTimeData();
}

BOOST_AUTO_TEST_SUITE_END()
