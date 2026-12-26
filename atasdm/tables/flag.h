/*!
 * \file flag.h
 * \brief Structure that describes the flag table
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2026-Jan-19 Initial revision
 */

#ifndef ASDMLIB_TABLE_FLAG_H
#define ASDMLIB_TABLE_FLAG_H

#include "include/types.h"
#include "include/types/polarizationtype.h"
#include "include/types/tag.h"
#include "include/types/times.h"

/*!
 * \brief The maximum length of a reason string for a flagging entry
 */
#define ASDMLIB_FLAGREASON_LENGTH 1024

/*!
 * \brief Our type definition for the Flag structure
 */
typedef struct flag_table_s FlagTable;

/*!
 * \brief Structure for the (A)SDM flag table
 */
struct flag_table_s {
  /*!
   * \brief The ID tag for this flag
   */
  FlagTag flagId;
  /*!
   * \brief The start time of this flagging entry
   */
  ArrayTime startTime;
  /*!
   * \brief The end time of this flagging entry
   */
  ArrayTime endTime;
  /*!
   * \brief The reason for this flagging entry
   */
  char reason[ASDMLIB_FLAGREASON_LENGTH];
  /*!
   * \brief The number of antennas affected by this flagging entry
   *
   * A value of 0 here means "all antennas".
   */
  int numAntenna;
  /*!
   * \brief The IDs of the antennas affected by this flagging entry
   *
   * This array has length numAntenna.
   */
  AntennaTag *antennaId;
  /*!
   * \brief The number of polarisations affected by this flagging entry
   *
   * A value of 0 here means "all polarisations".
   */
  int numPolarizationType;
  /*!
   * \brief The types of polarisations affected by this flagging entry
   *
   * This array has length numPolarizationType.
   */
  PolarizationType *polarizationType;
  /*!
   * \brief The number of spectral windows affected by this flagging
   *        entry
   *
   * A value of 0 here means "all spectral windows".
   */
  int numSpectralWindow;
  /*!
   * \brief The IDs of the spectral windows affected by this flagging
   *        entry
   *
   * This array has length numSpectralWindow.
   */
  SpectralWindowTag *spectralWindowId;
  /*!
   * \brief The number of antennas paired with the specified antennas to
   *        form the baselines to be flagged by this entry
   *
   * A value of 0 here means "all other antennas".
   */
  int numPairedAntenna;
  /*!
   * \brief The IDs of the antennas to use as baseline pairs to the
   *        antennas specified in antennaId
   *
   * This array has length numPairedAntenna.
   */
  AntennaTag *pairedAntennaId;
  /*!
   * \brief The number of channel flagging specifications in this flagging
   *        entry
   *
   * A value of 0 here means "all channels flagged".
   */
  int numChan;
  /*!
   * \brief The list of channels to flag
   *
   * This 2D array has length numChan x 3. The second dimension has 3
   * elements per channel, with the first element being the ID of the
   * spectral window that contains the channels to flag, the second element
   * being the first channel to flag within that spectral window, and
   * the third element being the last channel to flag within that spectral
   * window.
   */
  int **channel;
  /*!
   * \brief This is a linked list
   */
  FlagTable *next;
};

// Our table routines.
FlagTable* new_FlagTable_row(
    FlagTable** head, const char* reason, ArrayTime start_time,
    ArrayTime end_time, int num_antennas, AntennaTag* antennas,
    int num_polarisations, PolarizationType* polarisations,
    int num_spectral_windows, SpectralWindowTag* spectral_windows,
    int num_paired_antennas, AntennaTag* paired_antennas);
void free_FlagTable_row(FlagTable* row);
void free_FlagTable(FlagTable** head);

#endif
