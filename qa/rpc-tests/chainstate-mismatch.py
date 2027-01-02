#!/usr/bin/env python3
# Copyright (c) 2027 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.
"""
Test the start with a chainstate that is ahead of the block index

The node must ask for a reindex instead of crashing with an assertion.
"""

import io
import os
import shutil
import subprocess

from test_framework.mininode import *
from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *

class ChainstateMismatchTest(BitcoinTestFramework):
    whitelist_local_peers = False  # connects a mininode peer from 127.0.0.1

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 2

    def setup_network(self, split=False):
        self.nodes = start_nodes(self.num_nodes, self.options.tmpdir)
        self.is_network_split = False

    def assert_asks_for_reindex(self, i):
        datadir = os.path.join(self.options.tmpdir, "node%d" % i)
        result = subprocess.run([os.getenv("DOGECOIND", "dogecoind"), "-datadir=" + datadir],
                                stderr=subprocess.PIPE, timeout=60)
        # The exit code is not checked, because dogecoind does not wait for its
        # threads after a failed start, and sometimes aborts while exiting.
        assert b"Please restart with -reindex" in result.stderr
        assert b"validation.cpp" not in result.stderr

        self.nodes[i] = start_node(i, self.options.tmpdir, ["-reindex"])

    def path(self, i, name=""):
        return os.path.join(self.options.tmpdir, "node%d" % i, "regtest", name)

    def run_test(self):
        hashes = self.nodes[0].generate(5)

        print("The block index only has the headers")
        headers = []
        for blockhash in hashes:
            header = CBlockHeader()
            header.deserialize(io.BytesIO(hex_str_to_bytes(self.nodes[0].getblockheader(blockhash, False))))
            headers.append(header)
        peer = SingleNodeConnCB()
        peer.add_connection(NodeConn('127.0.0.1', p2p_port(1), self.nodes[1], peer))
        NetworkThread().start()
        peer.wait_for_verack()
        message = msg_headers()
        message.headers = headers
        peer.send_and_ping(message)
        assert_equal(self.nodes[1].getblockchaininfo()["headers"], 5)
        assert_equal(self.nodes[1].getblockcount(), 0)
        peer.connection.disconnect_node()
        stop_nodes(self.nodes)

        shutil.rmtree(self.path(1, "chainstate"))
        shutil.copytree(self.path(0, "chainstate"), self.path(1, "chainstate"))
        self.assert_asks_for_reindex(1)

        print("The block index is missing")
        shutil.rmtree(self.path(0, "blocks"))
        self.assert_asks_for_reindex(0)
        assert_equal(self.nodes[0].getblockcount(), 0)


if __name__ == '__main__':
    ChainstateMismatchTest().main()
