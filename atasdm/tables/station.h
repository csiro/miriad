/*!
 * \file station.h
 * \brief Structure that describes all the stations in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-2 Initial revision
 */

#ifndef ASDMLIB_TABLE_STATION_H
#define ASDMLIB_TABLE_STATION_H

#include "include/types.h"

/*!
 * \brief Our type definition for the StationTable structure
 */
typedef struct station_table_s StationTable;

/*!
 * \brief Structure for the (A)SDM station table
 */
struct station_table_s {
  /*!
   * \brief The ID tag for this station
   */
  StationTag stationId;
  /*!
   * \brief The name of the station
   */
  char name[TAG_LENGTH];
  /*!
   * \brief The position of the station in XYZ
   */
  double position[3];
  /*!
   * \brief The station type
   */
  StationType type;
  /* \brief The station table can contain multiple rows, and we treat each row
   *        as a single entry on this linked list
   */
  StationTable *next;
};

// Routines we have to deal with this table, in station.c.
StationTable *search_StationTable(StationTable **head, char *name,
                                  StationType type);
StationTable *new_StationTable_row(StationTable **head, char *name, double xpos,
                                   double ypos, double zpos, StationType type);
void free_StationTable_row(StationTable *row);
void free_StationTable(StationTable **head);

#endif
