/*!
 * \file source.h
 * \brief Structure that describes the sources in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-31 Initial revision
 */

#ifndef ASDMLIB_TABLE_SOURCE_H
#define ASDMLIB_TABLE_SOURCE_H

#include "include/types.h"

/*!
 * \brief Our type definition for the Source structure.
 */
typedef struct source_table_s SourceTable;

/*!
 * \brief Structure for the (A)SDM source table
 */
struct source_table_s {
  /*!
   * \brief The ID for this source
   */
  int sourceId;
  /*!
   * \brief The time interval over which this information is valid
   */
  ArrayTimeInterval timeInterval;
  /*!
   * \brief The number of spectral windows using this source
   */
  int numSpectralWindows;
  /*!
   * \brief The corresponding spectral window tag for each window
   *        using this source
   */
  SpectralWindowTag *spectralWindowId;
  /*!
   * \brief An indication of the nature of the source
   */
  char code[TAG_LENGTH];
  /*!
   * \brief The direction of the source in radians for each of the
   *        two orthogonal directions in whatever coordinate system
   *        is being used
   */
  double direction[2];
  /*!
   * \brief The proper motion of the source for each direction, in
   *        radians per hour
   */
  double properMotion[2];
  /*!
   * \brief The name of the source
   */
  char sourceName[TAG_LENGTH];
  /*!
   * \brief The reference frame associated with direction and proper
   *        motion
   */
  DirectionReferenceCode directionCode;
  /*!
   * \brief If required, the equinox associated with the direction
   *        reference frame
   */
  ArrayTime directionEquinox;
  /*!
   * \brief This is a linked list
   */
  SourceTable *next;
  // There are a lot of other useful parameters in this table, but we
  // can put them in later.
};

// Routines we have to deal with this table, in source.c.
SourceTable* new_SourceTable_row(SourceTable** head,
                                 ArrayTime interval_start_time,
                                 SpectralWindowTag spectral_window_id,
                                 char* source_name, double left_coord,
                                 double right_coord, double left_proper_motion,
                                 double right_proper_motion, char* source_code,
                                 DirectionReferenceCode direction_code,
                                 ArrayTime direction_equinox);
SourceTable *find_SourceTable_row(SourceTable **head, int id);
void free_SourceTable_row(SourceTable *row);
void free_SourceTable(SourceTable **head);
void end_SourceTable_row(SourceTable** head, int id,
                         ArrayTime interval_end_time);

#endif
