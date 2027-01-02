#!/usr/bin/env python3
# Copyright (c) 2018 The Bitcoin Core developers
# Copyright (c) 2018 The Bitcoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import (
    assert_equal,
    assert_raises_jsonrpc,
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

        # Check that the error for a transaction with too many inputs says what to do
        self.nodes[0].sendmany("", {self.nodes[0].getnewaddress(): 2 for _ in range(700)})
        self.nodes[0].generate(1)
        balance = self.nodes[0].getbalance()
        assert_raises_jsonrpc(-4, "Transaction too large. Try to send a smaller amount, or split it into several transactions.",
                              self.nodes[0].sendtoaddress, self.nodes[0].getnewaddress(), balance, "", "", True)


if __name__ == '__main__':
    CreateTxWalletTest().main()
