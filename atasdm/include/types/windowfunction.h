/*!
 * \file windowfunction.h
 * \brief The definition of the WindowFunction enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_WINDOWFUNCTION_H
#define ASDMLIB_TYPES_WINDOWFUNCTION_H

/*!
 * \brief The window function enumeration
 */
typedef enum {
  /*!
   * \brief No windowing
   */
  WINDOWFUNCTION_UNIFORM = 0,
  /*!
   * \brief Raised cosine Hanning smoothing
   */
  WINDOWFUNCTION_HANNING,
  /*!
   * \brief Hamming smoothing
   */
  WINDOWFUNCTION_HAMMING,
  /*!
   * \brief Triangular Bartlett smoothing
   */
  WINDOWFUNCTION_BARTLETT,
  /*!
   * \brief Blackmann smoothing
   */
  WINDOWFUNCTION_BLACKMANN,
  /*!
   * \brief Blackmann-Harris smoothing
   */
  WINDOWFUNCTION_BLACKMANN_HARRIS,
  /*!
   * \brief Welch smoothing
   */
  WINDOWFUNCTION_WELCH,
  /*!
   * \brief The count of sideband processing modes
   */
  WINDOWFUNCTION_COUNT
} WindowFunction;

/*!
 * \brief The string array for the window function
 */
#define WINDOWFUNCTION_STRINGS                                                 \
  {                                                                            \
    "UNIFORM", "HANNING", "HAMMING", "BARTLETT", "BLACKMANN",                  \
        "BLACKMANN_HARRIS", "WELCH"                                            \
  }


#endif
