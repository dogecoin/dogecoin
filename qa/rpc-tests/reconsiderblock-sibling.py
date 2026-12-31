#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

#
# reconsiderblock after invalidateblock, one case at a time with --case.
#
# sibling:    a branch that was disconnected with an ancestor stays failed until it is
#             named. With two failure flags it was a failed child of no failed block.
# invalid:    an invalid block is named above an invalidated ancestor, and the tip it
#             leaves is a candidate.
# remembered: a block that was invalidated and reconsidered is not kept in
#             gFailedBlocks.
# written:    a block marked failed while the node looks for the best chain is still
#             failed after a restart.
#

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
from test_framework.blocktools import create_block, create_coinbase
from test_framework.mininode import ToHex


CASES = ['sibling', 'invalid', 'remembered', 'written']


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

    def restart(self):
        stop_nodes(self.nodes)
        self.nodes = start_nodes(1, self.options.tmpdir)

    def add_options(self, parser):
        parser.add_option("--case", dest="case", default=None, help="Run one of: " + ", ".join(CASES))

    def run_test(self):
        for case in [self.options.case] if self.options.case else CASES:
            print("case " + case)
            self.nodes[0].generate(10)
            getattr(self, case)()

    def sibling(self):
        node = self.nodes[0]
        height = node.getblockcount()
        parent, first = node.getblockhash(height - 2), node.getblockhash(height - 1)
        tip = node.getbestblockhash()

        # a branch of three beside the two that the first invalidateblock takes away
        node.invalidateblock(first)
        beside = node.generate(3)
        node.invalidateblock(parent)
        assert_equal(node.getblockcount(), height - 3)

        # the flags are read back from disk as they were written
        self.restart()
        node = self.nodes[0]
        assert_equal((self.status(tip), self.status(beside[-1])), ('invalid', 'invalid'))

        # the parent and the branch that was named are valid again, the other is not
        node.reconsiderblock(first)
        assert_equal(node.getbestblockhash(), tip)
        assert_equal(self.status(beside[-1]), 'invalid')

        # until it is named
        node.reconsiderblock(beside[0])
        assert_equal(node.getbestblockhash(), beside[-1])
        assert_equal(self.status(tip), 'valid-fork')
        node.generate(1)
        assert_equal(node.getblockcount(), height + 2)

    def invalid(self):
        node = self.nodes[0]
        height = node.getblockcount()
        top = node.getbestblockhash()
        bad = self.block(top, height + 1, 3)
        assert_equal(node.submitblock(ToHex(bad)), 'bad-cb-amount')
        node.invalidateblock(node.getblockhash(height - 3))
        assert_equal(node.getblockcount(), height - 4)

        # its ancestors are connected again and it fails again
        node.reconsiderblock(bad.hash)
        assert_equal(node.getbestblockhash(), top)
        assert_equal(self.status(bad.hash), 'invalid')
        node.generate(1)
        assert_equal(node.getblockcount(), height + 1)

    def remembered(self):
        node = self.nodes[0]
        height = node.getblockcount()
        named = node.getblockhash(height - 1)
        node.invalidateblock(named)
        node.reconsiderblock(named)
        assert_equal(node.getblockcount(), height)

        # a header above it on a branch that was never connected is taken
        first = self.block(named, height)
        assert_equal(node.submitblock(ToHex(first)), 'inconclusive')
        second = self.block(first.hash, height + 1)
        assert_equal(node.submitblock(ToHex(second)), None)
        assert_equal(node.getbestblockhash(), second.hash)

    def written(self):
        node = self.nodes[0]
        height = node.getblockcount()
        tip = node.getbestblockhash()
        side = self.block(node.getblockhash(height - 3), height - 2)
        assert_equal(node.submitblock(ToHex(side)), 'inconclusive')
        self.restart()
        node = self.nodes[0]
        node.invalidateblock(node.getblockhash(height - 4))
        node.reconsiderblock(tip)
        assert_equal(node.getbestblockhash(), tip)
        assert_equal(self.status(side.hash), 'invalid')
        self.restart()
        node = self.nodes[0]
        assert_equal(self.status(side.hash), 'invalid')
        node.reconsiderblock(side.hash)
        assert_equal(self.status(side.hash), 'valid-headers')



if __name__ == '__main__':
    ReconsiderBlockSiblingTest().main()
