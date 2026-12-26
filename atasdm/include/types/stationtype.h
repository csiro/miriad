/*!
 * \file stationtype.h
 * \brief The definition of the StationType enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_STATIONTYPE_H
#define ASDMLIB_TYPES_STATIONTYPE_H

/*!
 * \brief The StationType enumeration
 */
typedef enum {
  /*!
   * \brief The station type is an antenna pad, where an antenna might sit
   */
  ANTENNA_PAD = 0,
  /*!
   * \brief The station is a maintenance pad, where an antenn might sit while
   *        it is being maintained
   */
  MAINTENANCE_PAD,
  /*!
   * \brief The station is for a weather station
   */
  WEATHER_STATION,
  /*!
   * \brief The count of station types
   */
  STATIONTYPE_COUNT
} StationType;

/*!
 * \brief The string array for the StationType enumeration
 */
#define STATIONTYPE_STRINGS			\
  { "ANTENNA_PAD", "MAINTENANCE_PAD", "WEATHER_STATION" }


#endif
