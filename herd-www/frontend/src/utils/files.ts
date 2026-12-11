/**
 * Reads a text file and returns a promise with its contents
 * @param {File} file
 * @returns {string} file contents
 */
export function upload(file: File) {
  return new Promise<string | null>((resolve) => {
    const fr = new FileReader();
    // start to read the file object
    fr.readAsText(file)
    // add a callback to resolve the promise when the file has been read
    fr.onloadend = () => resolve(
      (typeof fr.result === 'string') ? fr.result : ''
    );
  });
}

/**
 * Download a file with the specified name a content
 * @param {string} filename The name of the file to download
 * @param {string} text The text content of the file to be downloaded
 */
export function download(filename: string, text: string) {
  downloadRaw(filename, 'data:text/plain;charset=utf-8,' + encodeURIComponent(text));
}

/**
 * Download a file with the specified name a content
 * @param {string} filename The name of the file to download
 * @param {string} dataURL The data URL to download
 */
export function downloadRaw(filename: string, dataURL: string) {
  // create a link element
  const element = document.createElement('a');
  // encode the contents of the file
  element.setAttribute('href', dataURL);
  // set the download filename
  element.setAttribute('download', filename);
  // click on the link to download the file
  element.click();
}
