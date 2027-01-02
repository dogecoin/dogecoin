#!/usr/bin/env python3
# Copyright (c) 2018-2019 The Bitcoin Core developers
# Copyright (c) 2027 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.
"""Test the blocksdir option."""

import os
import subprocess
import time

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import assert_equal, start_node, stop_node

class BlocksdirTest(BitcoinTestFramework):

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self):
        self.nodes = []
        self.is_network_split = False

    def run_test(self):
        datadir = os.path.join(self.options.tmpdir, "node0", "regtest")
        blocksdir = os.path.join(self.options.tmpdir, "blocksdir")
        args = ["-blocksdir=" + blocksdir]

        print("Start with a blocksdir that does not exist")
        node_dir = os.path.join(self.options.tmpdir, "node0")
        result = subprocess.run([os.getenv("DOGECOIND", "dogecoind"), "-datadir=" + node_dir] + args,
                                stderr=subprocess.PIPE, timeout=60)
        assert_equal(result.returncode, 1)
        assert b"Specified blocks directory" in result.stderr
        assert not os.path.exists(blocksdir)

        print("Start with an existing blocksdir")
        os.mkdir(blocksdir)
        self.nodes = [start_node(0, self.options.tmpdir, args)]
        self.nodes[0].generate(10)
        for name in ["blk00000.dat", "rev00000.dat"]:
            assert os.path.isfile(os.path.join(blocksdir, "regtest", "blocks", name))
            assert not os.path.exists(os.path.join(datadir, "blocks", name))
        assert os.path.isdir(os.path.join(datadir, "blocks", "index"))

        print("Reindex from the blocksdir")
        stop_node(self.nodes[0], 0)
        self.nodes[0] = start_node(0, self.options.tmpdir, args + ["-reindex", "-checkblockindex=1"])
        while self.nodes[0].getblockcount() < 10:
            time.sleep(0.1)
        assert_equal(self.nodes[0].getblockcount(), 10)


if __name__ == '__main__':
    BlocksdirTest().main()
