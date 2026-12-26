/*!
 * \file syscal.h
 * \brief Structure that keeps information about the system temperatures
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2026-May-13 Initial revision
 */

#ifndef ASDMLIB_TABLE_SYSCAL_H
#define ASDMLIB_TABLE_SYSCAL_H

#include <stdbool.h>

#include "include/types.h"

/*!
 * \brief An enumeration that can be used to specify which parameter
 *        is being set in some of our function calls
 */
typedef enum {
  SYSCAL_TYPE_TCAL = 0,
  SYSCAL_TYPE_TRX,
  SYSCAL_TYPE_TSKY,
  SYSCAL_TYPE_TSYS,
  SYSCAL_TYPE_TANT,
  SYSCAL_TYPE_TANTTSYS,
  SYSCAL_TYPE_PHASEDIFF
} SysCalType;

/*!
 * \brief Our type definition for the SysCal structure
 */
typedef struct syscal_table_s SysCal;

/*!
 * \brief Structure for the (A)SDM syscal table
 */
struct syscal_table_s {
  /*!
   * \brief The antenna this entry relates to
   */
  AntennaTag antennaId;
  /*!
   * \brief The spectral window this entry relates to
   */
  SpectralWindowTag spectralWindowId;
  /*!
   * \brief The time interval over which this information is valid
   */
  ArrayTimeInterval timeInterval;
  /*!
   * \brief The feed this entry relates to
   */
  int feedId;
  /*!
   * \brief The number of receptors this entry has information for
   */
  int numReceptor;
  /*!
   * \brief The number of frequency channels in the spectra below
   */
  int numChan;
  /*!
   * \brief Whether the calibration temperature array has valid info
   */
  bool tcalFlag;
  /*!
   * \brief The calibration temperatures
   *
   * This is a 2D array of length numReceptor x numChan.
   */
  double **tcalSpectrum;
  /*!
   * \brief Whether the receiver temperature array has valid info
   */
  bool trxFlag;
  /*!
   * \brief The receiver temperatures
   *
   * This is a 2D array of length numReceptor x numChan
   */
  double **trxSpectrum;
  /*!
   * \brief Whether the sky temperature array has valid info
   */
  bool tskyFlag;
  /*!
   * \brief The sky temperatures
   *
   * This is a 2D array of length numReceptor x numChan
   */
  double **tskySpectrum;
  /*!
   * \brief Whether the system temperature array has valid info
   */
  bool tsysFlag;
  /*!
   * \brief The system temperatures
   *
   * This is a 2D array of length numReceptor x numChan
   */
  double **tsysSpectrum;
  /*!
   * \brief Whether the antenna Tant array has valid info
   */
  bool tantFlag;
  /*!
   * \brief The antenna Tant spectrum
   *
   * This is a 2D array of length numReceptor x numChan
   */
  double **tantSpectrum;
  /*!
   * \brief Whether the antenna Tant/Tsys array has valid info
   */
  bool tantTsysFlag;
  /*!
   * \brief The antenna Tant/Tsys spectrum
   *
   * This is a 2D array of length numReceptor x numChan
   */
  double **tantTsysSpectrum;
  /*!
   * \brief Whether the phase difference array has valid info
   */
  bool phaseDiffFlag;
  /*!
   * \brief The phase difference spectrum
   *
   * This is a 2D array of length numReceptor x numChan
   */
  double **phaseDiffSpectrum;
  /*!
   * \brief This is a linked list
   */
  SysCal *next;
};

// Routines we have to deal with this table, in syscal.c.
SysCal* new_SysCal_row(SysCal** head, AntennaTag antenna_id,
                       SpectralWindowTag spectral_window_id, int feed_id,
                       ArrayTime interval_start_time,
                       ArrayTime interval_end_time, int num_receptors,
                       int num_chan);
SysCal* fill_SysCal_spectrum(SysCal* syscal_row, SysCalType syscal_type,
			     int receptor_idx, int num_chan, double* spec);
void free_SysCal_row(SysCal* row);
void free_SysCal(SysCal** head);

#endif
