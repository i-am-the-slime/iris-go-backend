export const fromInt = (degrees) => degrees | 0;
export const toInt = (degrees) => degrees;
export const warmer = (degrees) => (by) => (degrees + by) | 0;
export const tenths = (degrees) => (degrees * 10) | 0;
export const freezing = 0;
