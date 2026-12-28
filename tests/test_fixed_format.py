import copybook


def test_numbered_copybook(tmp_path):
    # Columns 1-6 and 73-80 can contain sequence numbers. A comment
    # indicator in column 7 applies even when its sequence area is blank.
    lines = [
        "123456*01 COMMENTED-OUT.",
        "123456 01 WORK-BOOK.",
        "123456* 10 TAX-RATE PIC S9(13)V9(2)",
        "      *    SIGN LEADING SEPARATE.",
        "123456  10 AMOUNT PIC S9(4)V9(2).",
    ]
    contents = "\r\n".join(line.ljust(72) + "12345678" for line in lines)
    source = tmp_path / "numbered.cpy"
    source.write_bytes(contents.encode("ascii"))

    for root in (copybook.parse_string(contents, fixed_format=True),
                 copybook.parse_file(source, fixed_format=True)):
        assert [field.name for field in root.flatten()] == ["WORK-BOOK", "AMOUNT"]
        assert root.get_total_length() == 6


def test_fixed_format_keeps_column_72_and_continued_clauses():
    text = "\n".join([
        "       01 WORK-BOOK.",
        "000100  10 AMOUNT PIC S9(4)V9(2)",
        "000101-" + "SIGN LEADING SEPARATE.".rjust(65) + "000001",
    ])
    amount = copybook.parse_string(text, fixed_format=True).children[0]
    assert amount.name == "AMOUNT"
    assert amount.get_total_length() == 7


def test_default_does_not_truncate_source_at_column_72():
    text = "       01 WORK-BOOK.\n" + " " * 72 + "10 AMOUNT PIC X."
    assert copybook.parse_string(text).children[0].name == "AMOUNT"
