#!/usr/bin/env python3
# Copyright (c) 2018 The Bitcoin Core developers
# Copyright (c) 2018 The Bitcoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import (
    assert_equal,
)


class CreateTxWalletTest(BitcoinTestFramework):
    def set_test_params(self):
        self.setup_clean_chain = False
        self.num_nodes = 1

    def run_test(self):
        # Check that we have some (old) blocks and that anti-fee-sniping is disabled
        assert_equal(self.nodes[0].getblockchaininfo()['blocks'], 120)
        txid = self.nodes[0].sendtoaddress(self.nodes[0].getnewaddress(), 1)
        tx = self.nodes[0].decoderawtransaction(self.nodes[0].gettransaction(txid)['hex'])
        assert_equal(tx['locktime'], 0)

        # Check that anti-fee-sniping is enabled when we mine a recent block
        self.nodes[0].generate(1)
        txid = self.nodes[0].sendtoaddress(self.nodes[0].getnewaddress(), 1)
        tx = self.nodes[0].decoderawtransaction(self.nodes[0].gettransaction(txid)['hex'])
        assert 0 < tx['locktime'] <= 121

        self.test_shuffled_inputs()

    def test_shuffled_inputs(self):
        # Create 20 more coins and fund a transaction that needs all coins
        node = self.nodes[0]
        node.sendmany("", {node.getnewaddress(): 10 for _ in range(20)})
        node.generate(1)
        rawtx = node.createrawtransaction([], {node.getnewaddress(): node.getbalance()})

        def inputs():
            funded = node.fundrawtransaction(rawtx, {"subtractFeeFromOutputs": [0]})
            return [(vin['txid'], vin['vout']) for vin in node.decoderawtransaction(funded['hex'])['vin']]

        # The same coins are used in a different order every time. The chance
        # that two orders are the same by accident is less than 1 in 20!
        first, second = inputs(), inputs()
        assert len(first) >= 20
        assert_equal(sorted(first), sorted(second))
        assert first != second


if __name__ == '__main__':
    CreateTxWalletTest().main()
