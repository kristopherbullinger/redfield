import sys
import json

def main():
    inp_len_bytes = sys.stdin.buffer.read(4)
    inp_len = int.from_bytes(bytes(inp_len_bytes), byteorder="little")
    inp = sys.stdin.read(inp_len)
    req = json.loads(inp)
    resp = {
        "filenames": ["example.py"],
        "contents": [contents],
    }
    resp_s = json.dumps(resp)
    resp_len = len(resp_s)
    sys.stdout.buffer.write(resp_len.to_bytes(4, byteorder="little"))
    sys.stdout.write(resp_s)
    
contents = """
 print("hello")
"""

if __name__ == "__main__":
    main()
