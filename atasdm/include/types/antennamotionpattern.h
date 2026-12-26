/*!
 * \file antennamotionpattern.h
 * \brief The definition of the AntennaMotionPattern enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Apr-26 Initial revision
 */

#ifndef ASDMLIB_TYPES_ANTENNAMOTIONPATTERN_H
#define ASDMLIB_TYPES_ANTENNAMOTIONPATTERN_H

/*!
 * \brief The AntennaMotionPattern enumeration
 */
typedef enum {
  /*!
   * \brief No pattern
   */
  ANTENNAMOTIONPATTERN_NONE = 0,
  /*!
   * \brief Crossed-scan (continuous pattern)
   */
  ANTENNAMOTIONPATTERN_CROSS_SCAN,
  /*!
   * \brief Spiral pattern
   */
  ANTENNAMOTIONPATTERN_SPIRAL,
  /*!
   * \brief Circular pattern
   */
  ANTENNAMOTIONPATTERN_CIRCLE,
  /*!
   * \brief Three points pattern
   */
  ANTENNAMOTIONPATTERN_THREE_POINTS,
  /*!
   * \brief Four points pattern
   */
  ANTENNAMOTIONPATTERN_FOUR_POINTS,
  /*!
   * \brief Five points pattern
   */
  ANTENNAMOTIONPATTERN_FIVE_POINTS,
  /*!
   * \brief Reserved for development
   */
  ANTENNAMOTIONPATTERN_TEST,
  /*!
   * \brief Unspecified pattern
   */
  ANTENNAMOTIONPATTERN_UNSPECIFIED,
  /*!
   * \brief A star pattern
   */
  ANTENNAMOTIONPATTERN_STAR,
  /*!
   * \brief A Lissajous figure
   */
  ANTENNAMOTIONPATTERN_LISSAJOUS,
  /*!
   * \brief The count of antenna motion patterns
   */
  ANTENNAMOTIONPATTERN_COUNT
} AntennaMotionPattern;

/*!
 * \brief The string array for the AntennaMotionPattern enumeration
 */
#define ANTENNAMOTIONPATTERN_STRINGS                                           \
  {                                                                            \
    "NONE", "CROSS_SCAN", "SPIRAL", "CIRCLE", "THREE_POINTS", "FOUR_POINTS",   \
        "FIVE_POINTS", "TEST", "UNSPECIFIED", "STAR", "LISSAJOUS"              \
  }

#endif
