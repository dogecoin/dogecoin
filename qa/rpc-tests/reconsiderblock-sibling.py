#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

#
# reconsiderblock with a branch beside the one it names.
#
# invalidateblock marks what it disconnects as failed. reconsiderblock clears the
# block it names with its descendants and its ancestors, so a branch that was
# disconnected with an ancestor stays failed until it is named itself. With two
# failure flags that branch was a failed child of no failed block and the node
# stopped in CheckBlockIndex.
#

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
from test_framework.blocktools import create_block, create_coinbase
from test_framework.mininode import ToHex


class ReconsiderBlockSiblingTest(BitcoinTestFramework):
    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self, split=False):
        self.nodes = start_nodes(1, self.options.tmpdir)
        self.is_network_split = False

    def block(self, parent, height, value=1):
        coinbase = create_coinbase(height)
        coinbase.vout[0].nValue *= value
        coinbase.rehash()
        block = create_block(int(parent, 16), coinbase, self.nodes[0].getblockheader(parent)['time'] + 1)
        block.solve()
        return block

    def tips(self):
        return sorted((tip['height'], tip['status']) for tip in self.nodes[0].getchaintips())

    def status(self, block):
        return [tip['status'] for tip in self.nodes[0].getchaintips() if tip['hash'] == block][0]

    def run_test(self):
        node = self.nodes[0]
        node.generate(10)
        parent, first = node.getblockhash(8), node.getblockhash(9)
        tip = node.getbestblockhash()

        # a branch of three beside the two that the first invalidateblock takes away
        node.invalidateblock(first)
        beside = node.generate(3)
        node.invalidateblock(parent)
        assert_equal(node.getblockcount(), 7)

        # the flags are read back from disk as they were written
        stop_nodes(self.nodes)
        self.nodes = start_nodes(1, self.options.tmpdir)
        node = self.nodes[0]
        assert_equal(self.tips(), [(7, 'active'), (10, 'invalid'), (11, 'invalid')])

        # the parent and the branch that was named are valid again, the other is not
        node.reconsiderblock(first)
        assert_equal(node.getbestblockhash(), tip)
        assert_equal(self.tips(), [(10, 'active'), (11, 'invalid')])

        # until it is named
        node.reconsiderblock(beside[0])
        assert_equal(node.getbestblockhash(), beside[-1])
        assert_equal(self.tips(), [(10, 'valid-fork'), (11, 'active')])
        node.generate(1)
        assert_equal(node.getblockcount(), 12)

        # an invalid block is named after an ancestor was invalidated: its ancestors are
        # connected again, it fails again, and the tip it leaves is a candidate
        top = node.getbestblockhash()
        bad = self.block(top, 13, 3)
        assert_equal(node.submitblock(ToHex(bad)), 'bad-cb-amount')
        node.invalidateblock(node.getblockhash(9))
        assert_equal(node.getbestblockhash(), tip)
        node.reconsiderblock(bad.hash)
        assert_equal(node.getbestblockhash(), top)
        assert (13, 'invalid') in self.tips()
        node.generate(1)
        assert_equal(node.getblockcount(), 13)

        # a block that was invalidated and reconsidered is no longer remembered as failed:
        # a header above it on a branch that was never connected is taken
        named = node.getblockhash(12)
        node.invalidateblock(named)
        node.reconsiderblock(named)
        assert_equal(node.getblockcount(), 13)
        first = self.block(named, 13)
        assert_equal(node.submitblock(ToHex(first)), 'inconclusive')
        second = self.block(first.hash, 14)
        assert_equal(node.submitblock(ToHex(second)), None)
        assert_equal(node.getbestblockhash(), second.hash)

        # a branch that was never connected is marked failed when the node looks for
        # the best chain, and a restart reads that back
        side = self.block(node.getblockhash(11), 12)
        assert_equal(node.submitblock(ToHex(side)), 'inconclusive')
        stop_nodes(self.nodes)
        self.nodes = start_nodes(1, self.options.tmpdir)
        node = self.nodes[0]
        node.invalidateblock(node.getblockhash(10))
        node.reconsiderblock(second.hash)
        assert_equal(node.getbestblockhash(), second.hash)
        assert_equal(self.status(side.hash), 'invalid')
        stop_nodes(self.nodes)
        self.nodes = start_nodes(1, self.options.tmpdir)
        node = self.nodes[0]
        assert_equal(self.status(side.hash), 'invalid')
        node.reconsiderblock(side.hash)
        assert_equal(self.status(side.hash), 'valid-headers')


if __name__ == '__main__':
    ReconsiderBlockSiblingTest().main()
