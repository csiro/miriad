/*!
 * \file syspower.h
 * \brief Structure that keeps information about the noise diode states
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2026-May-13 Initial revision
 */

#ifndef ASDMLIB_TABLE_SYSPOWER_H
#define ASDMLIB_TABLE_SYSPOWER_H

#include "include/types.h"

/*!
 * \brief Our type definition for the SysPower structure
 */
typedef struct syspower_table_s SysPower;

/*!
 * \brief The maximum number of receptors supported by this table
 *
 * This is to simplify memory management, but realistically I can't
 * imagine using any more than two receptors, and we're supporting
 * more than that.
 */
#define SYSPOWER_MAX_NUM_RECEPTORS 4

/*!
 * \brief Structure for the (A)SDM syspower table
 */
struct syspower_table_s {
  /*!
   * \brief The antenna this entry relates to
   */
  AntennaTag antennaId;
  /*!
   * \brief The spectral window this entry relates to
   */
  SpectralWindowTag spectralWindowId;
  /*!
   * \brief The feed this entry relates to
   */
  int feedId;
  /*!
   * \brief The time interval over which this information is valid
   */
  ArrayTimeInterval timeInterval;
  /*!
   * \brief The number of receptors this entry has information for
   */
  int numReceptor;
  /*!
   * \brief The switched power difference, or what ATCA calls the
   *        synchronously demodulated output (SDO)
   *
   * This is an array of length numReceptor.
   */
  double switchedPowerDifference[SYSPOWER_MAX_NUM_RECEPTORS];
  /*!
   * \brief The switched power sum, or what ATCA would call 
   *        double the gated total power (2 x GTP)
   */
  double switchedPowerSum[SYSPOWER_MAX_NUM_RECEPTORS];
  /*!
   * \brief The requantizer gain, or the gain inserted after the
   *        synchronous power detector
   */
  double requantizerGain[SYSPOWER_MAX_NUM_RECEPTORS];
  /*!
   * \brief This is a linked list
   */
  SysPower *next;
};

// Routines we have to deal with this table, in syspower.c.
SysPower* new_SysPower_row(SysPower** head, AntennaTag antenna_id,
                           SpectralWindowTag spectral_window_id, int feed_id,
                           ArrayTime interval_start_time,
                           ArrayTime interval_end_time, int num_receptors,
                           double* power_diff, double* power_sum, double* gain);
void free_SysPower(SysPower** head);

#endif
