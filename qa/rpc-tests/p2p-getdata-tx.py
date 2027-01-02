#!/usr/bin/env python3
# Copyright (c) 2027 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.
"""
Test which transactions a peer can request with GETDATA

A transaction that was not announced to the peer must not be sent, even if it
was announced to another peer. The fee filter of a peer is used to keep the
node from announcing a transaction to it.
"""

import time

from test_framework.mininode import *
from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import *

UNCONDITIONAL_RELAY_DELAY = 120
NO_ANNOUNCEMENTS = 10000000000 * COIN

class TxRequestNode(SingleNodeConnCB):
    def __init__(self):
        super().__init__()
        self.announced = set()
        self.received = set()
        self.not_found = set()

    def on_inv(self, conn, message):
        self.announced.update(inv.hash for inv in message.inv)

    def on_tx(self, conn, message):
        message.tx.calc_sha256()
        self.received.add(message.tx.sha256)

    def on_notfound(self, conn, message):
        self.not_found.update(inv.hash for inv in message.vec)

    def set_fee_filter(self, feerate):
        self.send_message(msg_feefilter(feerate))
        self.sync()

    def sync(self):
        # The node sends announcements after it has processed the messages, so
        # they are complete when a second ping is answered.
        self.sync_with_ping()
        self.sync_with_ping()

    def can_get(self, txid):
        self.received.clear()
        self.not_found.clear()
        self.send_message(msg_getdata([CInv(1, txid)]))
        self.sync_with_ping()
        with mininode_lock:
            assert (txid in self.received) != (txid in self.not_found)
            return txid in self.received

class GetDataTxTest(BitcoinTestFramework):
    whitelist_local_peers = False  # connects mininode peers from 127.0.0.1

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1

    def setup_network(self, split=False):
        # Announcements to whitelisted peers are not delayed
        self.nodes = start_nodes(self.num_nodes, self.options.tmpdir, [["-whitelist=127.0.0.1"]])
        self.is_network_split = False

    def send_tx(self, utxo):
        node = self.nodes[0]
        raw = node.createrawtransaction([{"txid": utxo[0], "vout": 0}], {node.getnewaddress(): utxo[1] - 1})
        txid = node.sendrawtransaction(node.signrawtransaction(raw)["hex"])
        return (txid, utxo[1] - 1)

    def run_test(self):
        node = self.nodes[0]
        utxos = [(node.getblock(h)["tx"][0], 500000) for h in node.generate(65)[:4]]
        now = int(time.time())
        node.setmocktime(now)

        peer, other = TxRequestNode(), TxRequestNode()
        for p in (peer, other):
            p.add_connection(NodeConn('127.0.0.1', p2p_port(0), node, p))
        NetworkThread().start()
        for p in (peer, other):
            p.wait_for_verack()

        print("A transaction that was announced to another peer only is not sent")
        peer.set_fee_filter(NO_ANNOUNCEMENTS)
        parent = self.send_tx(utxos[0])
        txid = int(parent[0], 16)
        other.sync()
        peer.sync()
        assert txid in other.announced
        assert txid not in peer.announced
        assert other.can_get(txid)
        assert not peer.can_get(txid)

        print("An announced transaction is sent, then its parent can be requested")
        peer.set_fee_filter(0)
        child = int(self.send_tx(parent)[0], 16)
        peer.sync()
        assert child in peer.announced
        assert txid not in peer.announced
        assert not peer.can_get(txid)
        assert peer.can_get(child)
        assert peer.can_get(txid)

        print("A transaction is sent after a while without an announcement")
        peer.set_fee_filter(NO_ANNOUNCEMENTS)
        txid = int(self.send_tx(utxos[1])[0], 16)
        peer.sync()
        node.setmocktime(now + UNCONDITIONAL_RELAY_DELAY - 1)
        assert not peer.can_get(txid)
        node.setmocktime(now + UNCONDITIONAL_RELAY_DELAY)
        assert peer.can_get(txid)

        print("A transaction is sent after a mempool request")
        txid = int(self.send_tx(utxos[2])[0], 16)
        peer.sync()
        assert not peer.can_get(txid)
        peer.send_message(msg_mempool())
        peer.sync()
        assert peer.can_get(txid)

        print("An announced transaction is sent after it was mined")
        peer.set_fee_filter(0)
        txid = int(self.send_tx(utxos[3])[0], 16)
        peer.sync()
        assert txid in peer.announced
        node.generate(1)
        assert_equal(node.getrawmempool(), [])
        assert peer.can_get(txid)

        for p in (peer, other):
            p.connection.disconnect_node()

if __name__ == '__main__':
    GetDataTxTest().main()
