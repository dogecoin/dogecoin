#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

import threading
import time

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *


class InvalidateBlockConcurrentTest(BitcoinTestFramework):
    """A block is invalidated by one caller while another caller's reconsiderblock is connecting blocks towards it."""

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self, split=False):
        self.nodes = start_nodes(1, self.options.tmpdir, [["-checkblockindex=1"]])
        self.is_network_split = False

    def run_test(self):
        node = self.nodes[0]
        other = get_rpc_proxy(rpc_url(0), 0, timeout=120)
        blocks = node.generate(330)
        low, top = blocks[29], blocks[329]

        for delay in (0.02, 0.05, 0.1):
            node.invalidateblock(low)
            assert_equal(node.getblockcount(), 29)
            # 300 blocks are connected one at a time, with cs_main released between them
            errors = []

            def reconsider():
                try:
                    node.reconsiderblock(low)
                except Exception as e:
                    errors.append(e)

            caller = threading.Thread(target=reconsider)
            caller.start()
            time.sleep(delay)
            other.invalidateblock(top)
            caller.join()
            assert_equal(errors, [])
            assert_equal(other.getblockcount(), 329)
            assert_equal(other.getbestblockhash(), blocks[328])
            assert {'height': 330, 'hash': top, 'branchlen': 1, 'status': 'invalid'} in other.getchaintips()
            other.reconsiderblock(top)
            assert_equal(other.getbestblockhash(), top)


if __name__ == '__main__':
    InvalidateBlockConcurrentTest().main()
