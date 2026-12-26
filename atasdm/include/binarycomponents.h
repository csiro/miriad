/*!
 * \file binarycomponents.h
 * \brief Structure that holds binary data
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Jul-10 Initial revision
 */

#ifndef ASDMLIB_BINARYCOMPONENTS_H
#define ASDMLIB_BINARYCOMPONENTS_H

#include "include/types.h"

/*!
 * \brief Structure describing the sizes and types of the binary data
 */
typedef struct {
  /*!
   * \brief The size of the flags component
   */
  int flags_size;
  /*!
   * \brief The size of the actual times component
   */
  int actual_times_size;
  /*!
   * \brief The size of the actual durations component
   */
  int actual_durations_size;
  /*!
   * \brief The zero lags size
   */
  int zero_lags_size;
  /*!
   * \brief The size of the cross data
   */
  int cross_data_size;
  /*!
   * \brief The type of the cross data
   */
  CrossDataTypes cross_data_type;
  /*!
   * \brief The scaling factor for some of the cross types
   */
  float cross_scaling_factor;
  /*!
   * \brief The size of the auto data
   */
  int auto_data_size;
} BinaryComponentSizes;

/*!
 * \brief Structure to hold the binary data
 */
typedef struct {
  /*!
   * \brief The integration specification for this binary data
   */
  asdmlib_integration *integration;
  /*!
   * \brief The description of the components
   */
  BinaryComponentSizes *descriptions;
  /*!
   * \brief The flags are long unsigned 32-bit integers
   */
  int32_t *flags;
  /*!
   * \brief The actual times
   */
  ArrayTime *actual_times;
  /*!
   * \brief The actual durations
   */
  ArrayTime *actual_durations;
  /*!
   * \brief The zero flags are floats
   */
  float *zero_lags;
  /*!
   * \brief The cross data, if it's a floating point type
   */
  float *cross_data_float;
  /*!
   * \brief The cross data, if it's a short integer type (2-bytes)
   */
  short *cross_data_short;
  /*!
   * \brief The cross data, if it's a long integer type (4-bytes)
   */
  int *cross_data_long;
  /*!
   * \brief The auto data is always float
   */
  float *auto_data;
} BinaryComponents;


// Routines in binarycomponents.c
void free_BinaryComponents(BinaryComponents *comp);

#endif
