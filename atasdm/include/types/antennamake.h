/*!
 * \file antennamake.h
 * \brief The definition of the AntennaMake enumeration and strings
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_ANTENNAMAKE_H
#define ASDMLIB_TYPES_ANTENNAMAKE_H

/*!
 * \brief The different makes of antenna
 */
typedef enum {
  /*!
   * \brief 12m AEM antenna
   */
  ANTENNAMAKE_AEM_12 = 0,
  /*!
   * \brief 7m Mitsubishi antenna (ACA)
   */
  ANTENNAMAKE_MITSUBISHI_7,
  /*!
   * \brief 12m Mitsubishi antenna (ACA) (refurbished prototype)
   */
  ANTENNAMAKE_MITSUBISHI_12_A,
  /*!
   * \brief 12m Mitsubishi antenna (ACA) (production)
   */
  ANTENNAMAKE_MITSUBISHI_12_B,
  /*!
   * \brief 12m Vertex antenna prototype
   */
  ANTENNAMAKE_VERTEX_12_ATF,
  /*!
   * \brief 12m AEM antenna prototype
   */
  ANTENNAMAKE_AEM_12_ATF,
  /*!
   * \brief 12m Vertex antenna
   */
  ANTENNAMAKE_VERTEX_12,
  /*!
   * \brief 15m IRAM antenna
   */
  ANTENNAMAKE_IRAM_15,
  /*!
   * \brief Not defined or not applicable
   */
  ANTENNAMAKE_UNDEFINED,
  /*!
   * \brief The count of antenna makes
   */
  ANTENNAMAKE_COUNT
} AntennaMake;

/*!
 * \brief The string array for the AntennaMake enumeration
 */
#define ANTENNAMAKE_STRINGS                                                    \
  {                                                                            \
    "AEM_12", "MITSUBISHI_7", "MITSUBISHI_12_A", "MITSUBISHI_12_B",            \
        "VERTEX_12_ATF", "AEM_12_ATF", "VERTEX_12", "IRAM_15", "UNDEFINED"     \
  }



#endif
