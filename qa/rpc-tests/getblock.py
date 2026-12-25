#!/usr/bin/env python3
# Copyright (c) 2023 The Dogecoin Core Developers
# Distributed under the MIT software license, see the accompanying
# file COPYING or http://www.opensource.org/licenses/mit-license.php.

#
# Test getblock rpc call
#
from test_framework.test_framework import BitcoinTestFramework
from test_framework.util import (
    assert_equal,
    assert_raises_jsonrpc,
    start_node
)
from test_framework.blocktools import create_block, create_coinbase
from decimal import Decimal
import http.client
import json
import os
import logging
import urllib.parse

TESTSDIR = os.path.dirname(os.path.realpath(__file__))

class GetBlockTest(BitcoinTestFramework):

    start_height = 241
    max_stat_pos = 2

    def add_options(self, parser):
        parser.add_option('--gen-test-data', dest='gen_test_data',
                            default=False, action='store_true',
                            help='Generate test data')
        parser.add_option('--test-data', dest='test_data',
                            default='data/getblock.json',
                            action='store', metavar='FILE',
                            help='Test data file')

    def __init__(self):
        super().__init__()
        self.setup_clean_chain = True
        self.num_nodes = 1
        self.log = logging.getLogger("GetBlockTest")

    def setup_network(self, split=False):
        self.nodes = []
        self.nodes.append(start_node(0, self.options.tmpdir, ["-txindex"]))
        self.is_network_split=False
        self.sync_all()

    def get_block_data(self, verbosity):
        block_data = [self.nodes[0].getblock(blockhash=self.nodes[0].getblockhash(self.start_height + i), verbosity=verbosity) for i in range(self.max_stat_pos+1)]
        # Convert Decimal class to string
        if verbosity >= 1:
            for data in block_data:
                data['difficulty'] = str(data['difficulty'])
        if verbosity >= 2:
            for data in block_data:
                for tx in data['tx']:
                    for vout in tx['vout']:
                        vout['value'] = str(vout['value'])
        return block_data

    def generate_test_data(self, filename):
        mocktime = 1525107225
        self.nodes[0].setmocktime(mocktime)
        self.nodes[0].generate(241)

        address = self.nodes[0].getnewaddress()
        self.nodes[0].sendtoaddress(address=address, amount=100000, subtractfeefromamount=True)
        self.nodes[0].generate(1)
        self.sync_all()

        self.nodes[0].sendtoaddress(address=address, amount=100000, subtractfeefromamount=True)
        self.nodes[0].sendtoaddress(address=address, amount=100000, subtractfeefromamount=False)
        self.nodes[0].settxfee(amount=0.003)
        self.nodes[0].sendtoaddress(address=address, amount=10000, subtractfeefromamount=True)
        self.sync_all()
        self.nodes[0].generate(1)

        self.expected_data_0 = self.get_block_data(0)
        self.expected_data_1 = self.get_block_data(1)
        self.expected_data_2 = self.get_block_data(2)

        blocks = []
        tip = self.nodes[0].getbestblockhash()
        blockhash = None
        height = 0
        while tip != blockhash:
            blockhash = self.nodes[0].getblockhash(height)
            blocks.append(self.nodes[0].getblock(blockhash, False))
            height += 1

        to_dump = {
            'blocks': blocks,
            'mocktime': int(mocktime),
            'data_0': self.expected_data_0,
            'data_1': self.expected_data_1,
            'data_2': self.expected_data_2,
        }
        with open(filename, 'w', encoding="utf8") as f:
            json.dump(to_dump, f, sort_keys=True, indent=2)

    def load_test_data(self, filename):
        with open(filename, 'r', encoding="utf8") as f:
            d = json.load(f)
            blocks = d['blocks']
            mocktime = d['mocktime']
            self.expected_data_0 = d['data_0']
            self.expected_data_1 = d['data_1']
            self.expected_data_2 = d['data_2']

        # Set the timestamps from the file so that the nodes can get out of Initial Block Download
        self.nodes[0].setmocktime(mocktime)
        self.sync_all()

        for b in blocks:
            self.nodes[0].submitblock(b)


    def run_test(self):
        test_data = os.path.join(TESTSDIR, self.options.test_data)
        if self.options.gen_test_data:
            self.generate_test_data(test_data)
        else:
            self.load_test_data(test_data)

        self.sync_all()

        data_0 = self.get_block_data(0)
        data_1 = self.get_block_data(1)
        data_2 = self.get_block_data(2)
        data_true = self.get_block_data(True)
        data_false = self.get_block_data(False)

        # Test verbosity 1 (true) and 2 heights
        assert_equal(data_1[0]['height'], self.start_height)
        assert_equal(data_1[self.max_stat_pos]['height'], self.start_height + self.max_stat_pos)
        assert_equal(data_2[0]['height'], self.start_height)
        assert_equal(data_2[self.max_stat_pos]['height'], self.start_height + self.max_stat_pos)
        assert_equal(data_true[0]['height'], self.start_height)
        assert_equal(data_true[self.max_stat_pos]['height'], self.start_height + self.max_stat_pos)

        for i in range(self.max_stat_pos+1):
            # Make sure all valid data is included but nothing else is (only for verbosity 1 and 2)
            expected_keys_1 = self.expected_data_1[i].keys()
            assert_equal(set(data_1[i].keys()), set(expected_keys_1))
            expected_keys_2 = self.expected_data_2[i].keys()
            assert_equal(set(data_2[i].keys()), set(expected_keys_2))

            self.log.info('Checking block %d\n' % (i))
            assert_equal(data_0[i], self.expected_data_0[i])
            assert_equal(data_1[i], self.expected_data_1[i])
            assert_equal(data_2[i], self.expected_data_2[i])

            # Test backward-compatibility (0=false, 1=true)
            assert_equal(data_0[i], data_false[i])
            assert_equal(data_1[i], data_true[i])

            # Test that each transaction in verbosity 2 includes its hex,
            # in the same format as getrawtransaction
            assert_equal(len(data_2[i]['tx']), len(data_1[i]['tx']))
            for tx in data_2[i]['tx']:
                assert_equal(tx['hex'], self.nodes[0].getrawtransaction(tx['txid']))
                assert_equal(self.nodes[0].decoderawtransaction(tx['hex'])['txid'], tx['txid'])

        self.test_verbosity_3()

        # Test invalid parameters
        assert_raises_jsonrpc(-5, 'Block not found', self.nodes[0].getblock,
                                blockhash='0')
        assert_raises_jsonrpc(-5, 'Block not found', self.nodes[0].getblock,
                                blockhash='-1')

        # Mainchain's genesis block shouldn't be found on regtest
        assert_raises_jsonrpc(-5, 'Block not found', self.nodes[0].getblock,
                                blockhash='1a91e3dace36e2be3bf030a65679fe821aa1d6ef92e7c9902eb318182c355691')

        # Invalid number of args
        assert_raises_jsonrpc(-1, 'getblock "blockhash" ( verbosity )', self.nodes[0].getblock)


    def find_output(self, tx, address):
        for vout in tx["vout"]:
            if address in vout["scriptPubKey"].get("addresses", []):
                return vout["n"]
        raise AssertionError("output not found")

    def test_verbosity_3(self):
        node = self.nodes[0]

        # The loaded test chain was submitted, not mined, so mine spendable coins
        node.generate(110)

        # A transaction with two outputs, later spent by one transaction that
        # spends both, so one of the spent outputs is not the last remaining
        # output of its transaction (its undo record has no height)
        addr_a = node.getnewaddress()
        addr_b = node.getnewaddress()
        txid_two_outs = node.sendmany("", {addr_a: 1000, addr_b: 2000})
        node.generate(1)
        two_outs = node.getrawtransaction(txid_two_outs, 1)
        n_a = self.find_output(two_outs, addr_a)
        n_b = self.find_output(two_outs, addr_b)
        raw = node.createrawtransaction(
            [{"txid": txid_two_outs, "vout": n_a}, {"txid": txid_two_outs, "vout": n_b}],
            {node.getnewaddress(): 2999})
        txid_spends_both = node.sendrawtransaction(node.signrawtransaction(raw)["hex"])
        blockhash_both = node.generate(1)[0]

        # A transaction that spends only one output of a transaction that has
        # other outputs left unspent
        addr_c = node.getnewaddress()
        txid_partial_src = node.sendmany("", {addr_c: 1500, node.getnewaddress(): 2500})
        node.generate(1)
        partial_src = node.getrawtransaction(txid_partial_src, 1)
        raw = node.createrawtransaction(
            [{"txid": txid_partial_src, "vout": self.find_output(partial_src, addr_c)}],
            {node.getnewaddress(): 1499})
        txid_partial = node.sendrawtransaction(node.signrawtransaction(raw)["hex"])
        blockhash = node.generate(1)[0]

        block2 = node.getblock(blockhash, 2)
        block3 = node.getblock(blockhash, 3)

        # Verbosity 3 is verbosity 2 plus prevout and fee
        assert_equal(len(block3["tx"]), len(block2["tx"]))
        assert_equal(block3["tx"][0]["txid"], block2["tx"][0]["txid"])

        # Coinbase has no prevout and no fee
        assert "fee" not in block3["tx"][0]
        for vin in block3["tx"][0]["vin"]:
            assert "prevout" not in vin

        seen = set()
        for i in range(1, len(block3["tx"])):
            tx2 = block2["tx"][i]
            tx3 = block3["tx"][i]
            seen.add(tx3["txid"])

            # Everything from verbosity 2 is unchanged
            for key in tx2:
                if key != "vin":
                    assert_equal(tx3[key], tx2[key])
            assert_equal(len(tx3["vin"]), len(tx2["vin"]))

            total_in = Decimal(0)
            for vin2, vin3 in zip(tx2["vin"], tx3["vin"]):
                for key in vin2:
                    assert_equal(vin3[key], vin2[key])
                prevout = vin3["prevout"]
                # Only value and scriptPubKey, never height or generated
                assert_equal(set(prevout.keys()), set(["value", "scriptPubKey"]))
                prev_tx = node.getrawtransaction(vin3["txid"], 1)
                spent = prev_tx["vout"][vin3["vout"]]
                assert_equal(prevout["value"], spent["value"])
                assert_equal(prevout["scriptPubKey"], spent["scriptPubKey"])
                total_in += prevout["value"]

            total_out = sum([vout["value"] for vout in tx3["vout"]])
            assert_equal(tx3["fee"], total_in - total_out)
            # Fee matches what the wallet reports (wallet fee is negative)
            assert_equal(tx3["fee"], -node.gettransaction(tx3["txid"])["fee"])

        assert txid_partial in seen

        # The transaction spending both outputs is in the previous block
        block_both = node.getblock(blockhash_both, 3)
        both = [tx for tx in block_both["tx"] if tx["txid"] == txid_spends_both]
        assert_equal(len(both), 1)
        assert_equal(len(both[0]["vin"]), 2)
        for vin in both[0]["vin"]:
            prevout = vin["prevout"]
            assert_equal(set(prevout.keys()), set(["value", "scriptPubKey"]))
            spent = two_outs["vout"][vin["vout"]]
            assert_equal(prevout["value"], spent["value"])
            assert_equal(prevout["scriptPubKey"], spent["scriptPubKey"])
        assert_equal(both[0]["fee"], Decimal("1"))

        # The partial spend is in this block, and its prevout is present
        partial = [tx for tx in block3["tx"] if tx["txid"] == txid_partial]
        assert_equal(len(partial), 1)
        assert_equal(partial[0]["vin"][0]["prevout"]["value"], Decimal("1500"))

        # Verbosity 2 never has prevout or fee
        for tx in block2["tx"]:
            assert "fee" not in tx
            for vin in tx["vin"]:
                assert "prevout" not in vin

        # Genesis block: only a coinbase, no crash, no prevout, no fee
        genesis = node.getblock(node.getblockhash(0), 3)
        assert_equal(len(genesis["tx"]), 1)
        assert "fee" not in genesis["tx"][0]
        for vin in genesis["tx"][0]["vin"]:
            assert "prevout" not in vin

        # /rest/block stays the same as verbosity 2
        url = urllib.parse.urlparse(node.url)
        conn = http.client.HTTPConnection(url.hostname, url.port)
        conn.request("GET", "/rest/block/" + blockhash + ".json")
        rest_block = json.loads(conn.getresponse().read().decode("utf-8"), parse_float=Decimal)
        assert_equal(rest_block, block2)

        # A coinbase-only block still has undo data, and verbosity 3 succeeds
        coinbase_only = node.generate(1)[0]
        coinbase_only_3 = node.getblock(coinbase_only, 3)
        assert_equal(len(coinbase_only_3["tx"]), 1)
        assert "fee" not in coinbase_only_3["tx"][0]
        for vin in coinbase_only_3["tx"][0]["vin"]:
            assert "prevout" not in vin

        # A side-chain block that was never connected has no undo data.
        # Build a sibling of the tip and submit it; it must not become the tip.
        tip = node.getbestblockhash()
        tip_header = node.getblock(tip, 1)
        parent = tip_header["previousblockhash"]
        sibling = create_block(int(parent, 16), create_coinbase(tip_header["height"]), tip_header["time"] + 1)
        sibling.nNonce = tip_header["nonce"] + 1
        sibling.solve()
        submitted = node.submitblock(sibling.serialize().hex())
        assert submitted in (None, "inconclusive")
        assert_equal(node.getbestblockhash(), tip)
        side_tips = [t for t in node.getchaintips() if t["status"] in ("valid-fork", "valid-headers")]
        assert_equal(len(side_tips), 1)
        side_hash = side_tips[0]["hash"]
        side = node.getblock(side_hash, 3)
        assert_equal(side["confirmations"], -1)
        assert "fee" not in side["tx"][0]
        for vin in side["tx"][0]["vin"]:
            assert "prevout" not in vin

        # A block that was connected and later reorged off keeps its undo data
        stale_hash = blockhash_both
        stale_before = node.getblock(stale_hash, 3)
        height_before = node.getblockcount()
        node.invalidateblock(stale_hash)
        node.generate(height_before - node.getblockcount() + 1)
        node.reconsiderblock(stale_hash)
        stale = node.getblock(stale_hash, 3)
        assert_equal(stale["confirmations"], -1)
        assert_equal(stale["tx"][1].get("fee"), stale_before["tx"][1].get("fee"))
        assert "prevout" in stale["tx"][1]["vin"][0]

        # If undo data should be on disk but the undo file is gone, verbosity 3
        # returns an error. Verbosity 0, 1 and 2 still succeed.
        blocks_dir = os.path.join(self.options.tmpdir, "node0", "regtest", "blocks")
        rev_path = os.path.join(blocks_dir, "rev00000.dat")
        with open(rev_path, "rb") as rev_file:
            rev_backup = rev_file.read()
        active = node.getbestblockhash()
        os.remove(rev_path)
        try:
            node.getblock(active, 0)
            node.getblock(active, 1)
            node.getblock(active, 2)
            assert_raises_jsonrpc(-1, "Can't read undo data from disk", node.getblock, active, 3)
            # Genesis has no undo data, so it still omits prevout and fee
            genesis_missing = node.getblock(node.getblockhash(0), 3)
            assert "fee" not in genesis_missing["tx"][0]
        finally:
            with open(rev_path, "wb") as rev_file:
                rev_file.write(rev_backup)

        # A corrupted undo file is also an error at verbosity 3
        corrupted = bytearray(rev_backup)
        corrupted[12] ^= 0xff  # inside the first undo record, not the preallocated tail
        with open(rev_path, "wb") as rev_file:
            rev_file.write(corrupted)
        try:
            failed = False
            try:
                node.getblock(active, 3)
            except Exception as e:
                failed = "Can't read undo data from disk" in str(e)
            # The flipped byte may belong to another block, so check every
            # active-chain block that is expected to have undo data.
            if not failed:
                for height in range(1, node.getblockcount() + 1):
                    try:
                        node.getblock(node.getblockhash(height), 3)
                    except Exception as e:
                        if "Can't read undo data from disk" in str(e):
                            failed = True
                            break
            assert failed
            node.getblock(active, 2)
        finally:
            with open(rev_path, "wb") as rev_file:
                rev_file.write(rev_backup)

        # Restored undo data works again
        restored = node.getblock(active, 3)
        assert_equal(restored["hash"], active)


if __name__ == '__main__':
    GetBlockTest().main()
