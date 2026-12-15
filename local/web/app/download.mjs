// An exported session, saved as a file of the browser's downloads.
let url = null;

export function download({ name, bytes }, document, urls = URL) {
    // the last one is kept until now: the browser may still have been reading it
    if (url) urls.revokeObjectURL(url);
    url = urls.createObjectURL(new Blob([bytes], { type: 'application/x-tar' }));
    const link = document.createElement('a');
    link.href = url;
    link.download = name;
    link.click();
}
