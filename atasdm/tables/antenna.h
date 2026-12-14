/*!
 * \file antenna.h
 * \brief Structure that describes all the antennas in a dataset
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-7 Initial revision
 */

#ifndef ASDMLIB_TABLE_ANTENNA_H
#define ASDMLIB_TABLE_ANTENNA_H

#include "include/types.h"
#include "tables/station.h"

/*!
 * \brief Our type definition for the AntennaTable structure
 */
typedef struct antenna_table_s AntennaTable;

/*!
 * \brief Structure for the (A)SDM antenna table
 */
struct antenna_table_s {
  /*!
   * \brief The ID tag for this antenna
   */
  AntennaTag antennaId;
  /*!
   * \brief The name of the antenna
   */
  char name[TAG_LENGTH];
  /*!
   * \brief The make of the antenna
   */
  AntennaMake antennaMake;
  /*!
   * \brief The type of the antenna
   */
  AntennaType antennaType;
  /*!
   * \brief The diameter of the main reflector, in m, or the largest
   *        dimension for non-circular apertures
   */
  double dishDiameter;
  /*!
   * \brief The antenna's position, relative to the station reference
   *        point, in m
   */
  double position[3];
  /*!
   * \brief The position of the antenna phase reference point in the
   *        Yoke, relative to the antenna pedestal reference point
   */
  double offset[3];
  /*!
   * \brief The time of the position measurement
   */
  ArrayTime time;
  /*!
   * \brief The ID of the station upon which this antenna sits
   */
  StationTag stationId;
  /*!
   * \brief This is a linked list
   */
  AntennaTable *next;
};

// Routines we have to deal with this table, in antenna.c.
AntennaTable *new_AntennaTable_row(AntennaTable **head, char *name,
				   AntennaMake make, AntennaType type,
				   double diameter, double xpos, double ypos,
				   double zpos, double xoffset, double yoffset,
				   double zoffset, ArrayTime time,
				   StationTable *station);
void free_AntennaTable_row(AntennaTable *row);
void free_AntennaTable(AntennaTable **head);

#endif
