/*!
 * \file times.h
 * \brief Definitions for the time types required
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_TIMES_H
#define ASDMLIB_TYPES_TIMES_H

/*!
 * \brief A type definition for MJD in nanoseconds
 */
typedef unsigned long long int ArrayTime;
/*!
 * \brief A type definition for an interval in nanoseconds
 */
typedef long long int Interval;

/*!
 * \brief The ArrayTimeInterval type is a structure
 */
typedef struct {
  /*!
   * \brief The beginning of the time interval, as MJD in nanoseconds
   */
  ArrayTime start;
  /*!
   * \brief The duration of the interval, in microseconds
   */
  long long int duration;
} ArrayTimeInterval;

/*!
 * \brief A macro to turn an ArrayTimeinterval to a string
 */
#define ARRAYTIMEINTERVALSTRING(_s, _l, _v)                                    \
  snprintf(_s, _l, "%lld %lld", _v.start, _v.duration)


#endif
