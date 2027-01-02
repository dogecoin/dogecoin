#!/usr/bin/env python3
# Copyright (c) 2027 The Dogecoin Core developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.
"""Test RPC methods that return information and have no test of their own.

Where possible, the results are compared with values from other calls.
"""

from decimal import Decimal
import time

from test_framework.mininode import wait_until
from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import (
    assert_equal,
    assert_raises_jsonrpc,
    connect_nodes_bi,
    p2p_port,
    start_nodes,
)


class RPCInfoTest(BitcoinTestFramework):
    def __init__(self):
        super().__init__()
        self.num_nodes = 2
        self.setup_clean_chain = False

    def setup_network(self):
        self.nodes = start_nodes(self.num_nodes, self.options.tmpdir)
        connect_nodes_bi(self.nodes, 0, 1)
        self.is_network_split = False
        self.sync_all()

    def run_test(self):
        self.test_mining_info()
        self.test_memory_info()
        self.test_estimates()
        self.test_gettxout()
        self.test_mempool_entries()
        self.test_address_groupings()
        self.test_net_totals()
        self.test_added_nodes()

    def test_mining_info(self):
        print("Testing getdifficulty, getnetworkhashps, getmininginfo and getinfo")
        node = self.nodes[0]
        header = node.getblockheader(node.getbestblockhash())
        assert_equal(node.getdifficulty(), header['difficulty'])

        # work of the 10 blocks up to height 50, divided by the time they took
        headers = [node.getblockheader(node.getblockhash(height)) for height in range(40, 51)]
        times = [h['time'] for h in headers]
        work = int(headers[-1]['chainwork'], 16) - int(headers[0]['chainwork'], 16)
        expected = Decimal(work) / (max(times) - min(times))
        assert abs(Decimal(node.getnetworkhashps(10, 50)) - expected) < expected / 10**6

        info = node.getmininginfo()
        assert_equal(info['blocks'], header['height'])
        assert_equal(info['difficulty'], header['difficulty'])
        assert_equal(info['networkhashps'], node.getnetworkhashps())
        assert_equal(info['pooledtx'], 0)
        assert_equal(info['chain'], 'regtest')

        info = node.getinfo()
        assert_equal(info['blocks'], header['height'])
        assert_equal(info['difficulty'], header['difficulty'])
        assert_equal(info['balance'], node.getbalance())
        assert_equal(info['connections'], node.getconnectioncount())
        assert_equal(info['version'], node.getnetworkinfo()['version'])
        assert_equal(info['testnet'], False)

    def test_memory_info(self):
        print("Testing getmemoryinfo")
        locked = self.nodes[0].getmemoryinfo()['locked']
        assert locked['used'] > 0
        assert_equal(locked['used'] + locked['free'], locked['total'])
        assert locked['locked'] <= locked['total']
        assert locked['chunks_used'] > 0

    def test_estimates(self):
        print("Testing fee and priority estimates without data")
        node = self.nodes[0]
        assert_equal(node.estimatefee(2), -1)
        assert_equal(node.estimatepriority(2), -1)
        assert_equal(node.estimatesmartfee(2)['feerate'], -1)
        assert_equal(node.estimatesmartpriority(2)['priority'], -1)

    def find_vout(self, node, txid, amount):
        for vout in node.getrawtransaction(txid, True)['vout']:
            if vout['value'] == amount:
                return vout['n']
        raise AssertionError("no output with %s" % amount)

    def test_gettxout(self):
        print("Testing gettxout")
        node = self.nodes[0]
        coin = [c for c in node.listunspent() if c['vout'] == 0][0]
        txout = node.gettxout(coin['txid'], 0)
        assert_equal(txout['coinbase'], True)
        assert_equal(txout['value'], coin['amount'])
        assert_equal(txout['confirmations'], coin['confirmations'])
        assert_equal(txout['bestblock'], node.getbestblockhash())
        assert_equal(txout['scriptPubKey']['hex'], coin['scriptPubKey'])

        # spend this coin, and look at both transactions with and without the mempool
        address = node.getnewaddress()
        rawtx = node.createrawtransaction([{"txid": coin['txid'], "vout": 0}], {address: coin['amount'] - 1})
        txid = node.sendrawtransaction(node.signrawtransaction(rawtx)['hex'])
        assert_equal(node.gettxout(coin['txid'], 0), None)
        assert_equal(node.gettxout(coin['txid'], 0, False)['value'], coin['amount'])
        assert_equal(node.gettxout(txid, 0)['confirmations'], 0)
        assert_equal(node.gettxout(txid, 0, False), None)

        node.generate(1)
        assert_equal(node.gettxout(coin['txid'], 0, False), None)
        txout = node.gettxout(txid, 0, False)
        assert_equal(txout['confirmations'], 1)
        assert_equal(txout['coinbase'], False)
        assert_equal(txout['scriptPubKey']['addresses'], [address])

        # an output that does not exist
        assert_equal(node.gettxout(txid, 1), None)
        self.sync_all()

    def test_mempool_entries(self):
        print("Testing getmempoolentry, getmempoolancestors and getmempooldescendants")
        node = self.nodes[0]
        parent = node.sendtoaddress(node.getnewaddress(), 100)
        vout = self.find_vout(node, parent, 100)
        rawtx = node.createrawtransaction([{"txid": parent, "vout": vout}], {node.getnewaddress(): 99})
        child = node.sendrawtransaction(node.signrawtransaction(rawtx)['hex'])

        entry = node.getmempoolentry(child)
        assert_equal(entry, node.getrawmempool(True)[child])
        assert_equal(entry['fee'], 1)
        assert_equal(entry['depends'], [parent])
        assert_equal(entry['ancestorcount'], 2)
        assert_equal(node.getmempoolentry(parent)['descendantcount'], 2)

        assert_equal(node.getmempoolancestors(child), [parent])
        assert_equal(node.getmempoolancestors(parent), [])
        assert_equal(node.getmempooldescendants(parent), [child])
        assert_equal(node.getmempooldescendants(child), [])
        assert_equal(node.getmempooldescendants(parent, True), {child: entry})

        node.generate(1)
        self.sync_all()
        for method in (node.getmempoolentry, node.getmempoolancestors, node.getmempooldescendants):
            assert_raises_jsonrpc(-5, "Transaction not in mempool", method, child)

    def test_address_groupings(self):
        print("Testing listaddressgroupings")
        node = self.nodes[0]
        addresses = [node.getnewaddress("grouping"), node.getnewaddress()]
        coins = []
        for address in addresses:
            txid = node.sendtoaddress(address, 10)
            coins.append({"txid": txid, "vout": self.find_vout(node, txid, 10)})
        node.generate(1)

        def groups_of_addresses():
            groups = node.listaddressgroupings()
            return [[g for g in groups if address in [entry[0] for entry in g]][0] for address in addresses]

        first, second = groups_of_addresses()
        assert first != second
        assert [addresses[0], 10, "grouping"] in first
        assert addresses[1] not in [entry[0] for entry in first]

        # when both are spent in one transaction, they belong to the same group
        rawtx = node.createrawtransaction(coins, {self.nodes[1].getnewaddress(): 19})
        node.sendrawtransaction(node.signrawtransaction(rawtx)['hex'])
        node.generate(1)
        first, second = groups_of_addresses()
        assert_equal(first, second)
        assert [addresses[0], 0, "grouping"] in first
        self.sync_all()

    def test_net_totals(self):
        print("Testing getnettotals, ping and setnetworkactive")
        node = self.nodes[0]
        before = node.getnettotals()
        assert abs(before['timemillis'] / 1000 - time.time()) < 60
        assert_equal(before['uploadtarget']['target'], 0)
        assert_equal(before['uploadtarget']['target_reached'], False)

        # every peer answers a ping with a pong of 32 bytes
        node.ping()
        expected = before['totalbytesrecv'] + 32 * node.getconnectioncount()
        assert wait_until(lambda: node.getnettotals()['totalbytesrecv'] >= expected, timeout=30)
        assert node.getnettotals()['totalbytessent'] > before['totalbytessent']

        assert node.getconnectioncount() > 0
        node.setnetworkactive(False)
        assert_equal(node.getnetworkinfo()['networkactive'], False)
        assert wait_until(lambda: node.getconnectioncount() == 0, timeout=30)
        node.setnetworkactive(True)
        assert_equal(node.getnetworkinfo()['networkactive'], True)

    def test_added_nodes(self):
        print("Testing getaddednodeinfo")
        node = self.nodes[0]
        address = "127.0.0.1:%d" % p2p_port(1)
        assert_equal(node.getaddednodeinfo(), [])
        assert_raises_jsonrpc(-24, "Node has not been added", node.getaddednodeinfo, address)

        node.addnode(address, "add")
        assert wait_until(lambda: node.getaddednodeinfo(address)[0]['connected'], timeout=90)
        info = node.getaddednodeinfo()
        assert_equal(len(info), 1)
        assert_equal(info[0]['addednode'], address)
        assert_equal(info[0]['addresses'], [{"address": address, "connected": "outbound"}])

        node.addnode(address, "remove")
        assert_equal(node.getaddednodeinfo(), [])


if __name__ == '__main__':
    RPCInfoTest().main()
