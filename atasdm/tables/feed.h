/*!
 * \file feed.h
 * \brief Structure that describes a feed in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-17 Initial revision
 */

#ifndef ASDMLIB_TABLE_FEED_H
#define ASDMLIB_TABLE_FEED_H

#include <complex.h>
#include "include/types.h"

/*!
 * \brief Our type definition for the FeedTable structure
 */
typedef struct feed_table_s FeedTable;

/*!
 * \brief Structure for the (A)SDM feed table
 */
struct feed_table_s {
  /*!
   * \brief The ID for the feed
   */
  int feedId;
  /*!
   * \brief The number of antennas this feed is on
   */
  int numAntennas;
  /*!
   * \brief The list of antennas this feed is on
   *
   * This array should has length numAntennas.
   */
  AntennaTag *antennaId;
  /*!
   * \brief The number of receptors
   */
  int numReceptor;
  /*!
   * \brief The receiver ID
   *
   * This will give us the spectral windows this feed applies to,
   * along with the time interval.
   * This array has length numReceptor
   */
  int *receiverId;
  /*!
   * \brief The offsets of the beam (one pair per receptor)
   *
   * This 2D array has size numReceptor x 2, but there is a set of
   * offsets per antenna, so the first dimension has length
   * numAntenna.
   */
  double ***beamOffset;
  /*!
   * \brief The reference for the focus position (one triple
   *        per receptor)
   *
   * This 2D array has size numReceptor x 3, but there is a set of
   * references per antenna, so the first dimension has length
   * numAntenna.
   *
   * The positions are in m.
   */
  double ***focusReference;
  /*!
   * \brief The polarization type of each receptor in this feed
   *
   * This 1D array has size numReceptor.
   */
  PolarizationType *polarizationTypes;
  /*!
   * \brief The polarization response (one value per pair of
   *        receptors)
   *
   * This 2D array has size numReceptor x numReceptor, but there
   * is a response per antenna, so the first dimension has length
   * numAntenna. Also, each response is a complex number.
   */
  double complex ***polResponse;
  /*!
   * \brief The receptors angles (one value per receptor)
   *
   * This 1D array has size numReceptor. Values are in radians.
   */
  double *receptorAngle;
  /*!
   * \brief This is a linked list
   */
  FeedTable *next;
};

// Routines we have to deal with this table, in feed.c.
FeedTable *new_FeedTable_row(FeedTable **head, int num_receptors,
                             int receiver_id,
                             PolarizationType *polarization_types,
                             double *receptor_angles, double **beam_offsets,
                             double **focus_reference, AntennaTag antenna_ids);
void free_FeedTable_row(FeedTable *row);
void free_FeedTable(FeedTable **head);


#endif
