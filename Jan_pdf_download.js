// Jan_download_pdfs.js
import fs from "fs";
import path from "path";
import fetch from "node-fetch";

// Load JSON data
const dataPath = path.resolve("./speech_data_alt_links.json");
if (!fs.existsSync(dataPath)) {
  console.error("Cannot find speech_data_alt_links.json in current folder!");
  process.exit(1);
}

let speechData = JSON.parse(fs.readFileSync(dataPath, "utf-8"));

// Create a folder to save PDFs
const pdfFolder = path.resolve("./pdfs");
if (!fs.existsSync(pdfFolder)) {
  fs.mkdirSync(pdfFolder);
}

// Function to safely download one PDF
async function downloadPDF(url, savePath) {
  try {
    const response = await fetch(url, { redirect: "follow" });

    // Only continue if the response is actually a PDF
    const contentType = response.headers.get("content-type") || "";
    if (!contentType.includes("pdf")) {
      console.warn(`Not a PDF at ${url} (Content-Type: ${contentType})`);
      return false;
    }

    const buffer = await response.arrayBuffer();
    fs.writeFileSync(savePath, Buffer.from(buffer));
    return true;
  } catch (err) {
    console.warn(`Download failed for ${url}: ${err.message}`);
    return false;
  }
}

// Loop through records and download PDFs
for (let i = 0; i < speechData.length; i++) {
  const record = speechData[i];
  const pdfArray = record.english_pdf;

  if (
    !pdfArray ||
    !Array.isArray(pdfArray) ||
    pdfArray.length === 0 ||
    typeof pdfArray[0] !== "string" ||
    !pdfArray[0].startsWith("http")
  ) {
    console.log(`Skipping record ${i + 1}: invalid PDF URL`, pdfArray);
    continue;
  }

  const pdfUrl = pdfArray[0];
  let meetingIdRaw = record.meeting_record_href
    ? record.meeting_record_href[0].split("/").pop()
    : `record_${i + 1}`;
  const meetingId = meetingIdRaw.replace(/[^a-zA-Z0-9-_]/g, "_");
  const pdfPath = path.join(pdfFolder, `${meetingId}.pdf`);

  // Skip already downloaded PDFs
  if (fs.existsSync(pdfPath)) {
    console.log(`Skipping (already exists): ${pdfPath}`);
    record.pdf_path = pdfPath;
    continue;
  }

  console.log(`Downloading PDF ${i + 1} of ${speechData.length}: ${pdfUrl}`);

  const success = await downloadPDF(pdfUrl, pdfPath);

  if (success) {
    console.log(`Saved to ${pdfPath}`);
    record.pdf_path = pdfPath; // Add the saved path to JSON
  } else {
    console.log(`Failed to save ${pdfUrl}`);
  }

  // Optional: delay to avoid rate limits
  await new Promise((r) => setTimeout(r, 500));
}

// Save updated JSON with file paths
const updatedPath = path.resolve("./speech_data_with_pdf_paths.json");
fs.writeFileSync(updatedPath, JSON.stringify(speechData, null, 2), "utf-8");

console.log("Updated JSON saved as:", updatedPath);
