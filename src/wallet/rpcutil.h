// Copyright (c) 2022 The Dogecoin Core developers
// Distributed under the MIT software license, see the accompanying
// file COPYING or http://www.opensource.org/licenses/mit-license.php.

/**
 * Utility functions for RPC commands
 */
#ifndef DOGECOIN_WALLET_UTIL_H
#define DOGECOIN_WALLET_UTIL_H

#include "fs.h"
#include "util.h"

fs::path GetBackupDirFromInput(std::string strUserFilename);

/** Throws if a block of the active chain from nHeight on has been pruned. Requires cs_main. */
void EnsureBlocksAvailableFrom(int nHeight);

#endif // DOGECOIN_WALLET_UTIL_H
