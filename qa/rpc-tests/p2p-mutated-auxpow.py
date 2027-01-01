#!/usr/bin/env python3
# Copyright (c) 2026 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

#
# Who answers for a copy of a block with a damaged auxpow.
#
# The auxpow is not under the block's hash. One peer announces three blocks and sends the
# second and third, which are stored and wait for the first. Another peer sends a copy of
# each with one byte of its auxpow changed. The node drops the peer that sent the copies and
# keeps the one that sent the blocks.
#

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
from test_framework.mininode import *
from test_framework.scrypt_auxpow import mineScryptAux
from io import BytesIO


class Peer(SingleNodeConnCB):
    def on_getdata(self, conn, message):
        pass

    def on_inv(self, conn, message):
        pass


class msg_raw(object):
    def __init__(self, command, payload):
        self.command = command
        self.payload = payload

    def serialize(self):
        return self.payload

    def __repr__(self):
        return "msg_raw(%s, %d bytes)" % (self.command, len(self.payload))


def header_size(raw):
    # 80 bytes, then the auxpow: a coinbase, its block, a branch and index, the chain's
    # branch and index, and the parent header
    f = BytesIO(raw)
    f.read(80)
    CTransaction().deserialize(f)
    f.read(32)
    f.read(32 * deser_compact_size(f) + 4)
    f.read(32 * deser_compact_size(f) + 4)
    f.read(80)
    return f.tell()


class MutatedAuxpowTest(BitcoinTestFramework):
    whitelist_local_peers = False  # connects mininode peers from 127.0.0.1

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 2

    def setup_network(self, split=False):
        # node 1 makes the blocks and is never connected
        self.nodes = start_nodes(2, self.options.tmpdir)
        self.is_network_split = False

    def run_test(self):
        node, maker = self.nodes
        # past the height that auxpow starts at
        for h in maker.generate(30):
            node.submitblock(maker.getblock(h, False))
        height = node.getblockcount()
        assert_equal(height, 30)

        blocks = []
        for _ in range(3):
            assert mineScryptAux(maker, "00", True)
            blocks.append(hex_str_to_bytes(maker.getblock(maker.getbestblockhash(), False)))
        sizes = [header_size(b) for b in blocks]
        assert all(s > 80 for s in sizes)

        honest, other = Peer(), Peer()
        honest_conn = NodeConn('127.0.0.1', p2p_port(0), node, honest)
        other_conn = NodeConn('127.0.0.1', p2p_port(0), node, other)
        honest.add_connection(honest_conn)
        other.add_connection(other_conn)
        NetworkThread().start()
        honest.wait_for_verack()
        other.wait_for_verack()

        headers = ser_compact_size(3) + b"".join(b[:s] + b"\x00" for b, s in zip(blocks, sizes))
        honest.send_message(msg_raw(b"headers", headers))
        honest.send_message(msg_raw(b"block", blocks[1]))
        honest.send_message(msg_raw(b"block", blocks[2]))
        assert honest.sync_with_ping()
        assert_equal(node.getblockcount(), height)

        for b, s in zip(blocks[1:], sizes[1:]):
            # a byte of the parent header's merkle root, at the end of the auxpow
            copy = bytearray(b)
            copy[s - 80 + 36] ^= 1
            other.send_message(msg_raw(b"block", bytes(copy)))
        assert wait_until(lambda: other_conn.state == "closed" or honest_conn.state == "closed", timeout=20)
        print("peer that sent the blocks: %s, peer that sent the copies: %s, banscores left: %s"
              % (honest_conn.state, other_conn.state, [peer['banscore'] for peer in node.getpeerinfo()]))
        assert_equal(honest_conn.state, "connected")
        assert honest.sync_with_ping()
        assert_equal([peer['banscore'] for peer in node.getpeerinfo()], [0])

        # and the blocks are still the ones the first peer sent
        honest.send_message(msg_raw(b"block", blocks[0]))
        assert honest.sync_with_ping()
        assert_equal(node.getbestblockhash(), maker.getbestblockhash())
        honest_conn.disconnect_node()


if __name__ == '__main__':
    MutatedAuxpowTest().main()
