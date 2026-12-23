// Copyright (c) 2014-2016 The Bitcoin Core developers
// Copyright (c) 2021-2022 The Dogecoin Core developers
// Distributed under the MIT software license, see the accompanying
// file COPYING or http://www.opensource.org/licenses/mit-license.php.

#include "chainparams.h"
#include "validation.h"
#include "net.h"

#include "test/test_bitcoin.h"

#include <boost/signals2/signal.hpp>
#include <boost/test/unit_test.hpp>

BOOST_FIXTURE_TEST_SUITE(main_tests, TestingSetup)

bool ReturnFalse() { return false; }
bool ReturnTrue() { return true; }

BOOST_AUTO_TEST_CASE(test_combiner_all)
{
    boost::signals2::signal<bool (), CombinerAll> Test;
    BOOST_CHECK(Test());
    Test.connect(&ReturnFalse);
    BOOST_CHECK(!Test());
    Test.connect(&ReturnTrue);
    BOOST_CHECK(!Test());
    Test.disconnect(&ReturnFalse);
    BOOST_CHECK(Test());
    Test.disconnect(&ReturnTrue);
    BOOST_CHECK(Test());
}

BOOST_AUTO_TEST_CASE(low_work_header)
{
    // A chain of 1000 blocks with a constant difficulty.
    std::vector<CBlockIndex> blocks(1000);
    for (size_t i = 0; i < blocks.size(); i++) {
        blocks[i].pprev = i ? &blocks[i - 1] : NULL;
        blocks[i].nHeight = i;
        blocks[i].nBits = 0x1b0404cb;
        blocks[i].nChainWork = (i ? blocks[i - 1].nChainWork : arith_uint256(0)) + GetBlockProof(blocks[i]);
    }
    const CBlockIndex& tip = blocks.back();

    arith_uint256 target;
    target.SetCompact(tip.nBits);
    CBlockHeader same, easier8, easier32;
    same.nBits = tip.nBits;
    easier8.nBits = arith_uint256(target << 3).GetCompact();
    easier32.nBits = arith_uint256(target << 5).GetCompact();

    // Headers near the tip are always accepted.
    BOOST_CHECK(!IsLowWorkHeader(tip, tip, easier32));
    BOOST_CHECK(!IsLowWorkHeader(tip, blocks[999 - 100], easier32));
    BOOST_CHECK(!IsLowWorkHeader(tip, blocks[999 - LOW_WORK_HEADER_DEPTH], easier32));

    // Deep branches with a difficulty close to the tip's are accepted.
    BOOST_CHECK(!IsLowWorkHeader(tip, blocks[999 - 200], same));
    BOOST_CHECK(!IsLowWorkHeader(tip, blocks[999 - 200], easier8));
    BOOST_CHECK(!IsLowWorkHeader(tip, blocks[0], same));

    // Deep branches with a much lower difficulty are not.
    BOOST_CHECK(IsLowWorkHeader(tip, blocks[999 - LOW_WORK_HEADER_DEPTH - 1], easier32));
    BOOST_CHECK(IsLowWorkHeader(tip, blocks[999 - 200], easier32));
    BOOST_CHECK(IsLowWorkHeader(tip, blocks[0], easier32));
}

BOOST_AUTO_TEST_SUITE_END()
