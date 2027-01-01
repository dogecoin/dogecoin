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
# The same goes for a copy that repeats the last transaction, which keeps the merkle root.
#

from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *
from test_framework.mininode import *
from test_framework.blocktools import create_block, create_coinbase
from test_framework.script import CScript, OP_TRUE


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
        node.generate(70)
        # two outputs anyone can spend, for a block of three transactions
        coin = node.listunspent()[0]
        value = int(coin['amount'] * COIN) // 2 - COIN
        fund = CTransaction()
        fund.vin = [CTxIn(COutPoint(int(coin['txid'], 16), coin['vout']))]
        fund.vout = [CTxOut(value, CScript([OP_TRUE])), CTxOut(value, CScript([OP_TRUE]))]
        signed = node.signrawtransaction(bytes_to_hex_str(fund.serialize()))
        assert signed['complete']
        fundid = int(node.sendrawtransaction(signed['hex'], True), 16)
        node.generate(1)

        honest, other, repeater = Peer(), Peer(), Peer()
        honest_conn = NodeConn('127.0.0.1', p2p_port(0), node, honest)
        other_conn = NodeConn('127.0.0.1', p2p_port(0), node, other)
        repeater_conn = NodeConn('127.0.0.1', p2p_port(0), node, repeater)
        honest.add_connection(honest_conn)
        other.add_connection(other_conn)
        repeater.add_connection(repeater_conn)
        NetworkThread().start()
        honest.wait_for_verack()
        other.wait_for_verack()
        repeater.wait_for_verack()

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
        assert_equal([peer['banscore'] for peer in node.getpeerinfo()], [0, 0])

        # and the block is still the one the first peer sent
        honest.send_message(msg_block(first))
        assert honest.sync_with_ping()
        assert_equal(node.getbestblockhash(), second.hash)

        # a copy with its last transaction repeated has the header's merkle root
        third = create_block(second.sha256, create_coinbase(height + 3), when + 3)
        third.solve()
        fourth = create_block(third.sha256, create_coinbase(height + 4), when + 4)
        for n in range(2):
            spend = CTransaction()
            spend.vin = [CTxIn(COutPoint(fundid, n), b"", 0xffffffff)]
            spend.vout = [CTxOut(value - COIN, CScript([OP_TRUE]))]
            spend.rehash()
            fourth.vtx.append(spend)
        fourth.hashMerkleRoot = fourth.calc_merkle_root()
        fourth.solve()

        headers = msg_headers()
        headers.headers = [CBlockHeader(third), CBlockHeader(fourth)]
        honest.send_message(headers)
        honest.send_message(msg_block(fourth))
        assert honest.sync_with_ping()
        assert_equal(node.getbestblockhash(), second.hash)

        copy = CBlock(fourth)
        copy.vtx = fourth.vtx + [fourth.vtx[-1]]
        assert_equal(copy.calc_merkle_root(), fourth.hashMerkleRoot)
        repeater.send_message(msg_block(copy))
        assert wait_until(lambda: repeater_conn.state == "closed", timeout=20)
        assert honest.sync_with_ping()
        assert_equal([peer['banscore'] for peer in node.getpeerinfo()], [0])

        honest.send_message(msg_block(third))
        assert honest.sync_with_ping()
        assert_equal(node.getbestblockhash(), fourth.hash)
        honest_conn.disconnect_node()


if __name__ == '__main__':
    MutatedBlockTest().main()
