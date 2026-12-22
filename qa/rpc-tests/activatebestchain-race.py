#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

#
# Two nodes that mine at the same time.
#
# ActivateBestChain keeps the block it is working towards between steps and lets go of
# cs_main between them. With generate on one thread and the message thread on another,
# the second could connect past what the first was working towards, and the first then
# disconnected those blocks to get back to it. Regtest checks the block index after every
# change, and stopped on the tip that left:
#
#   validation.cpp: void CheckBlockIndex(...): Assertion `setBlockIndexCandidates.count(pindex)' failed.
#
# Nothing forces the two threads to meet, so this is a test that fails often without the
# fix and not always: of ten runs before it, six stopped, after 62 to 151 rounds.
# listtransactions.py has the same two calls once and fails for it now and then.
#

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
import threading, time

ROUNDS = 300


class ActivateBestChainRaceTest(BitcoinTestFramework):

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 2

    def setup_network(self, split=False):
        self.nodes = start_nodes(self.num_nodes, self.options.tmpdir)
        connect_nodes_bi(self.nodes, 0, 1)
        self.is_network_split = False

    def run_test(self):
        for r in range(ROUNDS):
            errors = []

            def mine(i, n):
                try:
                    get_rpc_proxy(rpc_url(i), i, timeout=60).generate(n)
                except Exception as e:
                    errors.append("node %d in round %d: %s" % (i, r, type(e).__name__))

            threads = [threading.Thread(target=mine, args=(0, 4 + r % 3)),
                       threading.Thread(target=mine, args=(1, 3 + r % 4))]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            for i in range(self.num_nodes):
                assert dogecoind_processes[i].poll() is None, "node %d stopped in round %d" % (i, r)
            assert_equal(errors, [])
        # a node does not serve a block it mined and never connected, and the
        # peer that asked for it disconnects when the download times out
        if not self.nodes[0].getpeerinfo() or not self.nodes[1].getpeerinfo():
            connect_nodes_bi(self.nodes, 0, 1)
        # the two can be left on tips of equal work, which another block decides
        for _ in range(10):
            time.sleep(1)
            if self.nodes[0].getbestblockhash() == self.nodes[1].getbestblockhash():
                break
            self.nodes[0].generate(1)
        sync_blocks(self.nodes)
        print("%d rounds of both nodes mining at once, and they are on %s at %d" % (
            ROUNDS, self.nodes[0].getbestblockhash()[:16], self.nodes[0].getblockcount()))


if __name__ == '__main__':
    ActivateBestChainRaceTest().main()
