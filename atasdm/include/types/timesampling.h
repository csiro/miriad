/*!
 * \file timesampling.h
 * \brief The definition of the TimeSampling enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_TIMESAMPLING_H
#define ASDMLIB_TYPES_TIMESAMPLING_H

/*!
 * \brief The TimeSampling enumeration
 */
typedef enum {
  /*!
   * \brief Part of an integration
   */
  TIMESAMPLING_SUBINTEGRATION = 0,
  /*!
   * \brief Part of a subscan. An integration may be composed of
   *        several sub-integrations
   */
  TIMESAMPLING_INTEGRATION,
  /*!
   * \brief The count of time sampling types
   */
  TIMESAMPLING_COUNT
} TimeSampling;

/*!
 * \brief The string array for the TimeSampling enumeration
 */
#define TIMESAMPLING_STRINGS                                                   \
  { "SUBINTEGRATION", "INTEGRATION" }


#endif
