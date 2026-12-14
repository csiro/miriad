/*!
 * \file weather.h
 * \brief Structure that holds meteorological data
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-8 Initial revision
 */

#ifndef ASDMLIB_TABLE_WEATHER_H
#define ASDMLIB_TABLE_WEATHER_H

#include <libxml/xmlwriter.h>
#include "include/errors.h"
#include "include/types.h"
#include "tables/station.h"

/*!
 * \brief Our type defintion for the WeatherTable structure
 */
typedef struct weather_table_s WeatherTable;

/*!
 * \brief Structure for the (A)SDM weather table
 */
struct weather_table_s {
  /*!
   * \brief The ID of the weather station providing this data
   */
  StationTag stationId;
  /*!
   * \brief The validity time duration for this data
   */
  ArrayTimeInterval timeInterval;
  /*!
   * \brief Atmospheric pressure in Pa
   */
  double pressure;
  /*!
   * \brief Relative humidity in %
   */
  double relHumidity;
  /*!
   * \brief Ambient temperature in K
   */
  double temperature;
  /*!
   * \brief The wind direction in radians, counted East from North
   */
  double windDirection;
  /*!
   * \brief Average wind speed during the interval in km/h
   */
  double windSpeed;
  /*!
   * \brief Maximum wind speed during the interval in km/h
   */
  double windMax;
  /*!
   * \brief The dew point temperature, in K
   */
  double dewPoint;
  /*!
   * \brief This is a linked list
   */
  WeatherTable *next;
};

// Routines we have to deal with this table, in weather.c.
WeatherTable *new_WeatherTable_row(WeatherTable **head, StationTable *station,
                                   ArrayTime start_time,
                                   long long int valid_duration,
                                   double temperature, double pressure,
                                   double rel_humidity, double wind_speed,
                                   double wind_max, double wind_direction);
void free_WeatherTable_row(WeatherTable *row);
void free_WeatherTable(WeatherTable **head);

#endif
