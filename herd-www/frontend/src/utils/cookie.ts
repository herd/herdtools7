/**
 * Gets the value of a cookie with the given name
 * @param {string} cookieName
 * @returns string cookie value or null (if cookie not found)
 */
export function getCookieValue(cookieName: string) {
  const cookie = document.cookie.split(';').find((val) => val.includes(cookieName));
  return (cookie !== undefined) ? cookie.split('=')[1] : null;
}
