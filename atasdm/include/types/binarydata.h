/*!
 * \file binarydata.h
 * \brief Definitions for the data in the binary objects
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jun-28 Initial revision
 */

#ifndef ASDMLIB_TYPES_BINARYDATA_H
#define ASDMLIB_TYPES_BINARYDATA_H

#include <stdint.h>

/*!
 * \brief The FLAGS table is a 32-bit integer
 */
typedef int32_t asdmbinarytype_flags;

/*!
 * \brief The ACTUAL_TIMES table is a 64-bit integer
 */
typedef int64_t asdmbinarytype_actual_times;

/*!
 * \brief The ACTUAL_DURATIONS table is a 64-bit integer
 */
typedef int64_t asdmbinarytype_actual_durations;

/*!
 * \brief The ZERO_LAGS table is a 32-bit float
 */
typedef float asdmbinarytype_zero_lags;

/*!
 * \brief The AUTO_DATA table is either 1- or 2- floats
 */
typedef union {
  float data[2];
} asdmbinarytype_auto_data;

/*!
 * \brief The CROSS_DATA table can be many different things
 */
typedef union {
  float fdata[2];
  int32_t idata[2];
  int16_t sdata[2];
} asdmbinarytype_cross_data;

/*!
 * The WEIGHTS table is not currently supported, but
 * we'll put it here when we do
 */


#endif
