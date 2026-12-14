/*!
 * \file receiver.h
 * \brief Structure that describes all the receivers in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-16 Initial revision
 */

#ifndef ASDMLIB_TABLE_RECEIVER_H
#define ASDMLIB_TABLE_RECEIVER_H

#include "include/types.h"

/*!
 * \brief Our type definition for the Receiver structure.
 */
typedef struct receiver_table_s ReceiverTable;

/*!
 * \brief Structure for the (A)SDM receiver table
 */
struct receiver_table_s {
  /*!
   * \brief The ID tag for this receiver
   */
  int receiverId;
  /*!
   * \brief The number of spectral windows using this receiver
   */
  int numSpectralWindows;
  /*!
   * \brief The corresponding spectral window tag for each window using
   *        this receiver
   */
  SpectralWindowTag *spectralWindowId;
  /*!
   * \brief The time interval for which this information is valid
   */
  ArrayTimeInterval timeInterval;
  /*!
   * \brief The name of the front end
   */
  char name[TAG_LENGTH];
  /*!
   * \brief The number of frequencies of the local oscillator
   */
  int numLO;
  /*!
   * \brief The frequency band for this receiver
   */
  ReceiverBand frequencyBand;
  /*!
   * \brief The frequencies of the local oscillator
   *
   * This array has length numLO.
   */
  double *freqLO;
  /*!
   * \brief The receiver sideband used.
   */
  ReceiverSideband receiverSideband;
  /*!
   * \brief The effect of each LO conversion
   *
   * This array has length numLO.
   */
  NetSideband *sidebandLO;
  /*!
   * \brief This is a linked list
   */
  ReceiverTable *next;
};

// Routines we have to deal with this table, in receiver.c.
ReceiverTable *new_ReceiverTable_row(
    ReceiverTable **head, SpectralWindowTag spectral_window_id,
    ArrayTime interval_start_time, char *receiver_name,
    ReceiverBand frequency_band, ReceiverSideband receiver_sideband, int num_lo,
    double *freq_lo, NetSideband *sideband_lo);
void free_ReceiverTable_row(ReceiverTable *row);
void free_ReceiverTable(ReceiverTable **head);
void end_ReceiverTable_row(ReceiverTable** head, int id,
                           ArrayTime interval_end_time);

#endif
