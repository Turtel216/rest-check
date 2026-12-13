// Package discover expands the <path> arguments into the sorted list of
// .rc test files to run.
//
// Directories are searched recursively, hidden directories and node_modules
// are skipped, and the result is sorted by slash-separated relative path.
// That order defines each Job's stable ID and the output order.
package discover
