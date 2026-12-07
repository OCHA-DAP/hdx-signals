import logging
import os
from concurrent.futures import ThreadPoolExecutor
from functools import partial

from openai import AzureOpenAI, BadRequestError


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
        The summary, or an empty string when the request is refused as invalid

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

    try:
        response = client.chat.completions.create(
            model=model,
            temperature=temperature,
            messages=[
                {"role": "system", "content": system_prompt},
                {"role": "user", "content": user_prompt + "" + info},
            ],
            **options,
        )
    except BadRequestError as e:
        logging.warning(f"OpenAI BadRequestError (request skipped): {e}")
        return ""

    txt = response.choices[0].message.content
    if location is not None:
        if location in txt:
            prompt_adjusted=(f"Please rewrite this short text to exclude the name {location}."
                             f" Keep the output the same length or shorter than the original input."
                             f" Here is the text to rewrite --> {txt}")
            try:
                response = client.chat.completions.create(
                    model=model,
                    temperature=temperature,
                    messages=[
                        {"role": "system", "content": system_prompt},
                        {"role": "user", "content": prompt_adjusted },
                    ],
                    **options,
                )
            except BadRequestError as e:
                logging.warning(f"OpenAI BadRequestError on location rewrite (skipped): {e}")
                return txt
            txt = response.choices[0].message.content
    return txt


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
