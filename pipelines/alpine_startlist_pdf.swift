// Read-only PDFKit backend for explicit late reconstruction, never model inputs.
import Foundation
import PDFKit
let args=CommandLine.arguments
if args.count != 2 { fatalError("One exact published start-list PDF required") }
guard let document=PDFDocument(url:URL(fileURLWithPath:args[1])),document.pageCount>0,document.pageCount<=10 else { fatalError("Invalid bounded PDF") }
var pages=[String]()
for index in 0..<document.pageCount { guard let page=document.page(at:index),let text=page.string else { fatalError("Missing PDF text") };pages.append(text) }
guard let created=document.documentAttributes?[PDFDocumentAttribute.creationDateAttribute] as? Date else { fatalError("Missing PDF creation time") }
let result:[String:Any] = ["pages":pages,"creation_utc":ISO8601DateFormatter().string(from:created)]
let data=try JSONSerialization.data(withJSONObject:result,options:[.sortedKeys])
if data.count>262144 {fatalError("PDF text bound exceeded")}
FileHandle.standardOutput.write(data)
