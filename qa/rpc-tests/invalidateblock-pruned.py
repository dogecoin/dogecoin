#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
from test_framework.blocktools import create_block, create_coinbase
from test_framework.mininode import CTxOut, ToHex


class InvalidateBlockPrunedTest(BitcoinTestFramework):
    """invalidateblock of a block whose file a pruned node has deleted is refused and changes nothing."""

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self, split=False):
        self.nodes = start_nodes(1, self.options.tmpdir, [["-prune=1", "-checkblockindex=1"]])
        self.is_network_split = False

    def run_test(self):
        node = self.nodes[0]
        node.generate(20)
        tip = node.getbestblockhash()
        header = node.getblockheader(tip)
        height, time = header['height'], header['time']
        # 140 blocks of 990 kB fill the first block file
        for _ in range(140):
            coinbase = create_coinbase(height + 1)
            coinbase.vout.append(CTxOut(0, b'\x6a' + bytes(990000)))
            coinbase.rehash()
            block = create_block(int(tip, 16), coinbase, time + 1)
            block.solve()
            assert_equal(node.submitblock(ToHex(block)), None)
            tip, height, time = block.hash, height + 1, time + 1
        for _ in range(15):
            node.generate(100)
        node.pruneblockchain(170)
        assert_raises_jsonrpc(-1, "pruned", node.getblock, node.getblockhash(100))
        best = node.getbestblockhash()
        assert_equal(node.getblockcount(), 1660)

        assert_raises_jsonrpc(-20, "Block data is pruned at or above the block", node.invalidateblock, node.getblockhash(100))
        assert_equal(node.getbestblockhash(), best)
        node.generate(1)
        assert_equal(node.getblockcount(), 1661)

        # a block above what was pruned is invalidated as before
        recent = node.getblockhash(1650)
        node.invalidateblock(recent)
        assert_equal(node.getblockcount(), 1649)
        node.reconsiderblock(recent)
        assert_equal(node.getblockcount(), 1661)


if __name__ == '__main__':
    InvalidateBlockPrunedTest().main()
