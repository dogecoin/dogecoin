#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

#
# Who answers for a damaged copy of a block.
#
# One peer announces two blocks and sends the second, which is stored and waits for the
# first. Another peer sends a copy of the second with other transactions under the same
# header. The node drops the peer that sent the copy and keeps the one that sent the block.
#

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
from test_framework.mininode import *
from test_framework.blocktools import create_block, create_coinbase


class Peer(SingleNodeConnCB):
    def on_getdata(self, conn, message):
        pass

    def on_inv(self, conn, message):
        pass


class MutatedBlockTest(BitcoinTestFramework):
    whitelist_local_peers = False  # connects mininode peers from 127.0.0.1

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self, split=False):
        self.nodes = start_nodes(1, self.options.tmpdir)
        self.is_network_split = False

    def run_test(self):
        node = self.nodes[0]
        node.generate(5)
        honest, other = Peer(), Peer()
        honest_conn = NodeConn('127.0.0.1', p2p_port(0), node, honest)
        other_conn = NodeConn('127.0.0.1', p2p_port(0), node, other)
        honest.add_connection(honest_conn)
        other.add_connection(other_conn)
        NetworkThread().start()
        honest.wait_for_verack()
        other.wait_for_verack()

        tip = node.getbestblockhash()
        height = node.getblockcount()
        when = node.getblockheader(tip)['time']
        first = create_block(int(tip, 16), create_coinbase(height + 1), when + 1)
        first.solve()
        second = create_block(first.sha256, create_coinbase(height + 2), when + 2)
        second.solve()

        headers = msg_headers()
        headers.headers = [CBlockHeader(first), CBlockHeader(second)]
        honest.send_message(headers)
        honest.send_message(msg_block(second))
        assert honest.sync_with_ping()
        assert_equal(node.getblockcount(), height)

        copy = CBlock(second)
        copy.vtx = [create_coinbase(height + 3)]
        other.send_message(msg_block(copy))
        assert wait_until(lambda: other_conn.state == "closed", timeout=20)
        assert honest.sync_with_ping()
        assert_equal([peer['banscore'] for peer in node.getpeerinfo()], [0])

        # and the block is still the one the first peer sent
        honest.send_message(msg_block(first))
        assert honest.sync_with_ping()
        assert_equal(node.getbestblockhash(), second.hash)
        honest_conn.disconnect_node()


if __name__ == '__main__':
    MutatedBlockTest().main()
