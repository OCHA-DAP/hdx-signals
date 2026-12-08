import logging
import os
from collections.abc import Callable
from concurrent.futures import ThreadPoolExecutor
from functools import partial

from openai import AzureOpenAI, BadRequestError

# Refused text of this length or shorter is dropped rather than split further
MIN_SPLIT_CHARS = 500


def get_summary(
    user_prompt: str,
    info: str,
    location: str | None = None,
    system_prompt: str = "You are a helpful assistant",
    model: str = "gpt-5",
    temperature: float = 1,
    reasoning_effort: str | None = None,
    timeout: float | None = None,
):
    """Generate a summary with Azure OpenAI.

    Args:
        user_prompt: Instructions for the summary, placed before `info`
        info: Information to summarise
        location: Name the summary must not contain. If it does, the model is
            asked once to rewrite the summary without it
        system_prompt: System prompt
        model: Name of the model deployment
        temperature: Sampling temperature
        reasoning_effort: Reasoning effort of the model, such as `"low"`. The
            default of the model when `None`
        timeout: Seconds to wait for a reply before the request is retried.
            The default of the client when `None`

    Returns:
        The summary. When the content filter refuses `info`, it is summarised
        in parts that are then summarised together. An empty string when the
        request is refused as invalid for another reason, or in every part

    Raises:
        RuntimeError: If the Azure OpenAI environment variables are not set
    """
    required_envs = [
        "AZURE_OPENAI_API_KEY",
        "AZURE_OPENAI_API_VERSION",
        "AZURE_OPENAI_ENDPOINT",
    ]
    missing = [e for e in required_envs if not os.getenv(e)]
    if missing:
        raise RuntimeError(f"Missing environment variables: {', '.join(missing)}")

    client = AzureOpenAI(
        api_key=os.getenv("AZURE_OPENAI_API_KEY"),
        api_version=os.getenv("AZURE_OPENAI_API_VERSION"),
        azure_endpoint=os.getenv("AZURE_OPENAI_ENDPOINT"),
        **({} if timeout is None else {"timeout": timeout}),
    )
    options = {} if reasoning_effort is None else {"reasoning_effort": reasoning_effort}

    def complete(content: str) -> str:
        response = client.chat.completions.create(
            model=model,
            temperature=temperature,
            messages=[
                {"role": "system", "content": system_prompt},
                {"role": "user", "content": content},
            ],
            **options,
        )
        return response.choices[0].message.content

    try:
        summaries = _summarise_parts(complete, user_prompt, info)
        if len(summaries) > 1:
            summaries = [complete(user_prompt + " ".join(summaries))]
    except BadRequestError as e:
        logging.warning(f"OpenAI BadRequestError (request skipped): {e}")
        return ""
    if not summaries:
        return ""

    txt = summaries[0]
    if location is not None and location in txt:
        prompt_adjusted = (
            f"Please rewrite this short text to exclude the name {location}."
            " Keep the output the same length or shorter than the original input."
            f" Here is the text to rewrite --> {txt}"
        )
        try:
            txt = complete(prompt_adjusted)
        except BadRequestError as e:
            logging.warning(
                f"OpenAI BadRequestError on location rewrite (skipped): {e}"
            )
    return txt


def _split_at_sentence(text: str) -> tuple[str, str]:
    """Split a text in two near its middle, at the end of a sentence if any.

    Args:
        text: Text to split, longer than one character

    Returns:
        The two parts, neither of them empty
    """
    midpoint = len(text) // 2
    boundary = text.rfind(". ", 0, midpoint)
    cut = midpoint if boundary == -1 else boundary + 2
    return text[:cut], text[cut:]


def _summarise_parts(
    complete: Callable[[str], str], user_prompt: str, info: str
) -> list[str]:
    """Summarise `info`, in ever smaller parts while the content filter refuses.

    The filter scores a request as a whole, so text that is refused together
    often passes once split. A refused text is halved and each half summarised
    on its own, so the text around the offending passage is still covered.

    Args:
        complete: Sends the content of a user message and returns the reply
        user_prompt: Instructions for the summary, placed before `info`
        info: Information to summarise

    Returns:
        The summaries of the parts, in order: one when `info` is accepted as a
        whole, none when it is refused down to `MIN_SPLIT_CHARS`

    Raises:
        BadRequestError: If a request is refused for another reason than the
            content filter
    """
    try:
        return [complete(user_prompt + info)]
    except BadRequestError as e:
        if e.code != "content_filter":
            raise
        if len(info) <= MIN_SPLIT_CHARS:
            logging.warning(
                f"Content filter refused {len(info)} characters (dropped): {e}"
            )
            return []
        logging.warning(
            f"Content filter refused {len(info)} characters, summarising in halves"
        )
        with ThreadPoolExecutor(max_workers=2) as executor:
            halves = executor.map(
                partial(_summarise_parts, complete, user_prompt),
                _split_at_sentence(info),
            )
            return [summary for half in halves for summary in half]


def get_summaries(
    user_prompt: str,
    infos: list[str],
    system_prompt: str = "You are a helpful assistant",
    reasoning_effort: str | None = None,
    timeout: float | None = None,
    max_workers: int = 8,
) -> list[str]:
    """Generate the summaries of several inputs with the same prompts at once.

    The requests are independent and spend their time waiting for the reply, so
    they are sent from `max_workers` threads instead of one after the other.

    Args:
        user_prompt: Instructions for the summaries, placed before each input
        infos: Information to summarise, one string per summary
        system_prompt: System prompt
        reasoning_effort: Reasoning effort of the model, see `get_summary()`
        timeout: Seconds to wait for each reply, see `get_summary()`
        max_workers: Number of requests sent at the same time

    Returns:
        The summaries, in the order of `infos`
    """
    summarise = partial(
        get_summary,
        user_prompt,
        system_prompt=system_prompt,
        reasoning_effort=reasoning_effort,
        timeout=timeout,
    )
    with ThreadPoolExecutor(max_workers=max_workers) as executor:
        return list(executor.map(summarise, infos))
