/*!
 * \file stokesparameter.h
 * \brief The definition of the StokesParameter enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-22 Initial revision
 */

#ifndef ASDMLIB_TYPES_STOKESPARAMETER_H
#define ASDMLIB_TYPES_STOKESPARAMETER_H

/*!
 * \brief The Stokes parameter enumeration
 */
typedef enum {
  /*!
   * \brief Stokes I
   */
  STOKESPARAMETER_I = 0,
  /*!
   * \brief Stokes Q
   */
  STOKESPARAMETER_Q,
  /*!
   * \brief Stokes U
   */
  STOKESPARAMETER_U,
  /*!
   * \brief Stokes V
   */
  STOKESPARAMETER_V,
  /*!
   * \brief Circular correlation product RR
   */
  STOKESPARAMETER_RR,
  /*!
   * \brief Circular correlation product RL
   */
  STOKESPARAMETER_RL,
  /*!
   * \brief Circular correlation product LR
   */
  STOKESPARAMETER_LR,
  /*!
   * \brief Circular correlation product LL
   */
  STOKESPARAMETER_LL,
  /*!
   * \brief Linear correlation product XX
   */
  STOKESPARAMETER_XX,
  /*!
   * \brief Linear correlation product XY
   */
  STOKESPARAMETER_XY,
  /*!
   * \brief Linear correlation product YX
   */
  STOKESPARAMETER_YX,
  /*!
   * \brief Linear correlation product YY
   */
  STOKESPARAMETER_YY,
  /*!
   * \brief Mixed correlation product RX
   */
  STOKESPARAMETER_RX,
  /*!
   * \brief Mixed correlation product RY
   */
  STOKESPARAMETER_RY,
  /*!
   * \brief Mixed correlation product LX
   */
  STOKESPARAMETER_LX,
  /*!
   * \brief Mixed correlation product LY
   */
  STOKESPARAMETER_LY,
  /*!
   * \brief Mixed correlation product XR
   */
  STOKESPARAMETER_XR,
  /*!
   * \brief Mixed correlation product XL
   */
  STOKESPARAMETER_XL,
  /*!
   * \brief Mixed correlation product YR
   */
  STOKESPARAMETER_YR,
  /*!
   * \brief Mixed correlation product YL
   */
  STOKESPARAMETER_YL,
  /*!
   * \brief Something else
   */
  STOKESPARAMETER_PP,
  /*!
   * \brief Something else
   */
  STOKESPARAMETER_PQ,
  /*!
   * \brief Something else
   */
  STOKESPARAMETER_QP,
  /*!
   * \brief Something else
   */
  STOKESPARAMETER_QQ,
  /*!
   * \brief Something else
   */
  STOKESPARAMETER_RCIRCULAR,
  /*!
   * \brief Something else
   */
  STOKESPARAMETER_LCIRCULAR,
  /*!
   * \brief Single dish polarization type
   */
  STOKESPARAMETER_LINEAR,
  /*!
   * \brief Polarized intensity
   */
  STOKESPARAMETER_PTOTAL,
  /*!
   * \brief Linearly-polarized intensity
   */
  STOKESPARAMETER_PLINEAR,
  /*!
   * \brief Polarization fraction
   */
  STOKESPARAMETER_PFTOTAL,
  /*!
   * \brief Linear polarization fraction
   */
  STOKESPARAMETER_PFLINEAR,
  /*!
   * \brief Linear polarization angle
   */
  STOKESPARAMETER_PANGLE,
  /*!
   * \brief The count of Stokes parameters
   */
  STOKESPARAMETER_COUNT
} StokesParameter;

/*!
 * \brief The string array for the Stokes parameters
 */
#define STOKESPARAMETER_STRINGS                                                \
  {                                                                            \
    "I", "Q", "U", "V", "RR", "RL", "LR", "LL", "XX", "XY", "YX", "YY", "RX",  \
        "RY", "LX", "LY", "XR", "XL", "YR", "YL", "PP", "PQ", "QP", "QQ",      \
        "RCIRCULAR", "LCIRCULAR", "LINEAR", "PTOTAL", "PLINEAR", "PFTOTAL",    \
        "PFLINEAR", "PANGLE"                                                   \
  }

#endif
