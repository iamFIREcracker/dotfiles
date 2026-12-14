# /// script
# dependencies = [
#   "extract-msg",
#   "markdownify",
# ]
# ///

import sys
import extract_msg
from markdownify import markdownify as md

def convert_msg_stdin_to_stdout():
    """Reads .msg from stdin, converts HTML to MD, and prints to stdout."""
    try:
        msg_bytes = sys.stdin.buffer.read()
        if not msg_bytes:
            print("Error: No data on stdin.", file=sys.stderr)
            sys.exit(1)

        # Open message from binary stream
        msg = extract_msg.openMsg(msg_bytes)
        
        # Metadata
        subject = msg.subject or "No Subject"
        sender = msg.sender or "Unknown Sender"
        date = msg.date or "Unknown Date"
        
        # Body Extraction Logic
        raw_body = msg.body
        html_body = msg.htmlBody
        
        # If there's an HTML body, convert it to Markdown
        # This prevents getting raw <html> tags in your output
        if html_body:
            decoded_html = html_body.decode('utf-8', errors='ignore')
            content = md(decoded_html, heading_style="ATX")
        elif raw_body:
            content = raw_body
        else:
            content = "_[No body content found]_"

        # AI-Ready Output
        output = [
            "---",
            f"subject: {subject}",
            f"from: {sender}",
            f"date: {date}",
            "---",
            "",
            content.strip()
        ]
        
        sys.stdout.write("\n".join(output) + "\n")
        sys.stdout.flush()
        msg.close()

    except Exception as e:
        print(f"Error: {e}", file=sys.stderr)
        sys.exit(1)

if __name__ == "__main__":
    convert_msg_stdin_to_stdout()

