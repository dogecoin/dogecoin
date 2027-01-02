#!/usr/bin/env python3
# Copyright (c) 2027 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

"""Test that coins locked with the option "persistent" are still locked after a restart"""

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import (
    assert_equal,
    assert_raises_jsonrpc,
    start_node,
    start_nodes,
    stop_node,
)

class WalletLockedCoinsTest(BitcoinTestFramework):
    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self):
        self.nodes = start_nodes(self.num_nodes, self.options.tmpdir)
        self.is_network_split = False

    def locked(self):
        return sorted(self.nodes[0].listlockunspent(), key=lambda o: (o["txid"], o["vout"]))

    def restart(self):
        stop_node(self.nodes[0], 0)
        self.nodes[0] = start_node(0, self.options.tmpdir)

    def run_test(self):
        persistent = {"persistent": True}
        self.nodes[0].generate(65)
        coins = [{"txid": u["txid"], "vout": u["vout"]} for u in self.nodes[0].listunspent()]
        coins = sorted(coins, key=lambda o: (o["txid"], o["vout"]))[:4]

        print("Only persistent locks are kept")
        self.nodes[0].lockunspent(False, coins[:1])
        self.nodes[0].lockunspent(False, coins[1:2], {"persistent": False})
        self.nodes[0].lockunspent(False, coins[2:], persistent)
        assert_equal(self.locked(), coins)
        self.restart()
        assert_equal(self.locked(), coins[2:])

        print("A lock in memory can be made persistent")
        self.nodes[0].lockunspent(False, coins[:1])
        self.nodes[0].lockunspent(False, coins[:1], persistent)
        self.restart()
        assert_equal(self.locked(), coins[:1] + coins[2:])

        print("Unlocking removes the lock from the wallet file")
        self.nodes[0].lockunspent(True, coins[:1])
        self.restart()
        assert_equal(self.locked(), coins[2:])

        print("Spending a locked coin removes the lock")
        raw = self.nodes[0].createrawtransaction(coins[2:3], {self.nodes[0].getnewaddress(): 499999})
        self.nodes[0].sendrawtransaction(self.nodes[0].signrawtransaction(raw)["hex"])
        assert_equal(self.locked(), coins[3:])
        self.restart()
        assert_equal(self.locked(), coins[3:])

        print("Unlocking all coins")
        self.nodes[0].lockunspent(False, coins[:2], persistent)
        self.nodes[0].lockunspent(True)
        self.restart()
        assert_equal(self.locked(), [])

        print("Invalid options")
        assert_raises_jsonrpc(-3, "Expected type object", self.nodes[0].lockunspent, False, coins[:1], True)
        assert_raises_jsonrpc(-3, "Unexpected key", self.nodes[0].lockunspent, False, coins[:1], {"persist": True})
        assert_equal(self.locked(), [])

if __name__ == '__main__':
    WalletLockedCoinsTest().main()
